use jomini::{binary::BinaryFlavor, Encoding, Utf8Encoding, Windows1252Encoding};
use std::borrow::Cow;

/// The eu4 binary flavor and text encoding
///
/// Strings are Windows-1252, except for:
///
/// - Strings from the Japanese and Chinese localization mods (both built on
///   EU4dll), which escape UCS-2 code points behind the control bytes `0x10` to
///   `0x13`. Vanilla saves never contain these bytes.
/// - UTF-8 that the game copies as is, like the names of players, mods, and save
///   files, and names from game files that are UTF-8. The game shows these
///   wrong, but other text is hardly ever valid UTF-8.
///
/// So each string is detected and decoded on its own.
#[derive(Debug, Default, Clone, Copy)]
pub struct Eu4Flavor(Windows1252Encoding);

impl Eu4Flavor {
    /// Creates a new eu4 flavor
    pub fn new() -> Self {
        Eu4Flavor(Windows1252Encoding::new())
    }
}

/// Returns true when every byte is ascii and none is below a space, as are the
/// control bytes that start an EU4dll escape.
///
/// Most strings are short, and wasm has no SIMD by default, so bytes are looked
/// at eight at a time instead of relying on a loop that vectorizes.
#[inline(always)]
fn is_plain(data: &[u8]) -> bool {
    /// Nonzero when a byte is below a space or not ascii.
    #[inline(always)]
    fn not_plain(x: u64) -> u64 {
        // The low 7 bits of a byte carry into its high bit when they are at
        // least a space, and never into the next byte.
        let low = x & 0x7f7f_7f7f_7f7f_7f7f;
        (x | !(low + 0x6060_6060_6060_6060)) & 0x8080_8080_8080_8080
    }

    if let (Some(first), Some(last)) = (data.first_chunk::<8>(), data.last_chunk::<8>()) {
        let mut bits = not_plain(u64::from_le_bytes(*first)) | not_plain(u64::from_le_bytes(*last));
        if data.len() > 16 {
            for word in data.as_chunks::<8>().0 {
                bits |= not_plain(u64::from_le_bytes(*word));
            }
        }
        bits == 0
    } else if let (Some(first), Some(last)) = (data.first_chunk::<4>(), data.last_chunk::<4>()) {
        let first = u64::from(u32::from_le_bytes(*first));
        let last = u64::from(u32::from_le_bytes(*last));
        not_plain(first | last << 32) == 0
    } else {
        data.iter().all(|b| matches!(b, b' '..=0x7f))
    }
}

impl Encoding for Eu4Flavor {
    #[inline]
    fn decode<'a>(&self, data: &'a [u8]) -> Cow<'a, str> {
        // Nearly all strings are plain ascii, which need no conversion
        if is_plain(data) {
            // Checking the last byte first takes fewer instructions in wasm
            let trimmed = match data.last() {
                Some(b) if b.is_ascii_whitespace() => data.trim_ascii_end(),
                _ => data,
            };
            debug_assert!(std::str::from_utf8(trimmed).is_ok());
            // SAFETY: every byte is ascii, and ascii is a subset of utf-8
            Cow::Borrowed(unsafe { std::str::from_utf8_unchecked(trimmed) })
        } else {
            decode_special(data)
        }
    }
}

/// Decodes a string that is not plain.
#[inline(never)]
fn decode_special(data: &[u8]) -> Cow<'_, str> {
    if data.iter().any(|&b| is_eu4dll_escape(b)) {
        // EU4dll escapes can start anywhere in a string, such as a Latin
        // family name followed by a localized suffix
        Cow::Owned(decode_eu4_escaped_text(data))
    } else if std::str::from_utf8(data).is_ok() {
        Utf8Encoding::decode(data)
    } else {
        Windows1252Encoding::decode(data)
    }
}

impl jomini::text::TextFlavor for Eu4Flavor {}

/// Returns true for the control bytes that start an EU4dll escape sequence
#[inline]
fn is_eu4dll_escape(b: u8) -> bool {
    b & 0xFC == 0x10
}

impl BinaryFlavor for Eu4Flavor {
    fn visit_f32(&self, data: [u8; 4]) -> f32 {
        // First encoding is an i32 that has a fixed point offset of 3 decimal digits
        i32::from_le_bytes(data) as f32 / 1000.0
    }

    fn visit_f64(&self, data: [u8; 8]) -> f64 {
        // Second encoding is Q49.15 with 5 fractional digits
        // https://en.wikipedia.org/wiki/Q_(number_format)
        let val = i64::from_le_bytes(data) as f64 / 32768.0;
        (val * 10_0000.0).round() / 10_0000.0
    }
}

/// Converts the EU4dll escaped encoding (Japanese and Chinese mods) into a utf-8 string
///
/// This function was converted from the original C++ code:
/// https://github.com/matanki-saito/EU4dll/blob/4b5e5e16ec09c6977f1c96dabc7e6bab16590b02/Plugin64/escape_tool.cpp
///
/// The author describes the encoding as: "Escaped Text -> wide char (ucs2) -> UTF 8"
///
/// The text between escapes is UTF-8 when it is valid, and else Windows-1252.
#[cold]
pub fn decode_eu4_escaped_text(mut input: &[u8]) -> String {
    const ELLIPSIS: u16 = '…' as u16;
    let mut wide_chars = Vec::with_capacity(input.len());

    while !input.is_empty() {
        let escape = input.iter().position(|&b| is_eu4dll_escape(b));
        let (text, rest) = input.split_at(escape.unwrap_or(input.len()));
        match std::str::from_utf8(text) {
            Ok(text) => wide_chars.extend(text.encode_utf16()),
            Err(_) => wide_chars.extend(text.iter().map(|&b| cp1252_to_ucs2(b) as u16)),
        }

        let Some((&escape, rest)) = rest.split_first() else {
            break;
        };
        let Some(([low, high], after)) = rest.split_first_chunk::<2>() else {
            wide_chars.push(ELLIPSIS);
            input = rest;
            continue;
        };
        input = after;

        // Apply escape transformations
        let sp = u32::from(u16::from_le_bytes([*low, *high]));
        let sp = match escape {
            0x11 => sp.saturating_sub(0xE),
            0x12 => sp + 0x900,
            0x13 => sp + 0x8F2,
            _ => sp,
        };
        wide_chars.push(u16::try_from(sp).unwrap_or(ELLIPSIS));
    }

    // Trailing whitespace is trimmed after the decode, as the last byte of
    // an escape payload can be an ascii whitespace byte
    let mut result = String::from_utf16_lossy(&wide_chars);
    let trimmed_len = result
        .trim_end_matches(|c: char| c.is_ascii_whitespace())
        .len();
    result.truncate(trimmed_len);
    result
}

/// Converts a CP1252 byte to its UCS-2 equivalent
fn cp1252_to_ucs2(cp: u8) -> u32 {
    match cp {
        0x80 => 0x20AC,     // Euro
        0x82 => 0x201A,     // Single low-9 quotation
        0x83 => 0x0192,     // Latin small f with hook
        0x84 => 0x201E,     // Double low-9 quotation
        0x85 => 0x2026,     // Horizontal ellipsis
        0x86 => 0x2020,     // Dagger
        0x87 => 0x2021,     // Double dagger
        0x88 => 0x02C6,     // Modifier letter circumflex
        0x89 => 0x2030,     // Per mille
        0x8A => 0x0160,     // Latin capital S with caron
        0x8B => 0x2039,     // Single left-pointing angle quotation
        0x8C => 0x0152,     // Latin capital ligature OE
        0x8E => 0x017D,     // Latin capital Z with caron
        0x91 => 0x2018,     // Left single quotation
        0x92 => 0x2019,     // Right single quotation
        0x93 => 0x201C,     // Left double quotation
        0x94 => 0x201D,     // Right double quotation
        0x95 => 0x2022,     // Bullet
        0x96 => 0x2013,     // En dash
        0x97 => 0x2014,     // Em dash
        0x98 => 0x02DC,     // Small tilde
        0x99 => 0x2122,     // Trade mark
        0x9A => 0x0161,     // Latin small s with caron
        0x9B => 0x203A,     // Single right-pointing angle quotation
        0x9C => 0x0153,     // Latin small ligature oe
        0x9E => 0x017E,     // Latin small z with caron
        0x9F => 0x0178,     // Latin capital Y with diaeresis
        _ => u32::from(cp), // Default: use the code point as-is
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_decode_matches_windows1252() {
        let flavor = Eu4Flavor::new();
        for len in 0..=40 {
            for fill in *b"a " {
                let mut data = vec![fill; len];
                assert_eq!(flavor.decode(&data), Windows1252Encoding::decode(&data));
                for i in 0..len {
                    for b in (0..=u8::MAX).filter(|&b| !is_eu4dll_escape(b)) {
                        data[i] = b;
                        let actual = flavor.decode(&data);
                        let expected = Windows1252Encoding::decode(&data);
                        assert_eq!(actual, expected, "{b:x} at {i} of {len}");
                        assert_eq!(
                            matches!(actual, std::borrow::Cow::Borrowed(_)),
                            matches!(expected, std::borrow::Cow::Borrowed(_)),
                        );
                    }
                    data[i] = fill;
                }
            }
        }
    }

    #[test]
    fn test_is_plain() {
        for len in 0..=40 {
            let mut data = vec![b'a'; len];
            assert!(is_plain(&data));
            for i in 0..len {
                for b in 0..=u8::MAX {
                    data[i] = b;
                    let expected = (b' '..=0x7f).contains(&b);
                    assert_eq!(is_plain(&data), expected, "{b:x} at {i} of {len}");
                }
                data[i] = b'a';
            }
        }
    }

    #[test]
    fn eu4_flavor_f64_rounding() {
        // This test was taken by running an observer game (plaintext)
        // with cloud auto save (binary) and comparing the two and
        // noticing that truncation instead of rounding would yield
        // `2.49859` instead of the expected `2.49860`
        let flavor = Eu4Flavor(Windows1252Encoding::new());
        let data: [u8; 8] = [210, 63, 1, 0, 0, 0, 0, 0];
        let actual = flavor.visit_f64(data);
        assert_eq!(actual, 2.49860);
    }

    #[test]
    fn eu4_escaped_text_keeps_backslashes() {
        // A latin name in quotes with a localized suffix: `"Foo" 隊`. Binary
        // strings have no escapes, so the flavor keeps the backslashes. Text
        // unescapes before it decodes, and no EU4dll payload byte is a
        // backslash or a quote.
        let data = b"\\\"Foo\\\" \x10\x8A\x96";
        let flavor = Eu4Flavor::new();
        assert_eq!(flavor.decode(data), "\\\"Foo\\\" 隊");
        assert_eq!(flavor.decode(&jomini::text::unescape(data)), "\"Foo\" 隊");
    }

    #[test]
    fn eu4_escaped_text_trims_trailing_whitespace() {
        let flavor = Eu4Flavor::new();
        assert_eq!(flavor.decode(b"\x10\x8A\x96 \n"), "隊");

        // The trailing space is the high byte of the em dash escape
        assert_eq!(flavor.decode(b"a\x10\x14\x20"), "a\u{2014}");
    }

    #[test]
    fn eu4_utf8_text() {
        let flavor = Eu4Flavor::new();
        let decode = |data| flavor.decode(data).into_owned();
        assert_eq!(decode("女仆事件框/Event ".as_bytes()), "女仆事件框/Event");
        assert_eq!(decode("Sneak 1 👉 2".as_bytes()), "Sneak 1 👉 2");

        // A player name that EU4dll escaped the end of
        assert_eq!(
            decode("千刃桃\x10\x07\x7f\x10\x05Z4".as_bytes()),
            "千刃桃缇娅4"
        );
        assert_eq!(decode("👉\x10\x07\x7f".as_bytes()), "👉缇");
    }

    #[test]
    fn eu4_invalid_utf8_is_windows1252() {
        let flavor = Eu4Flavor::new();
        assert_eq!(flavor.decode(b"Caf\xe9"), "Café");
        assert_eq!(flavor.decode(b"\xc3\xa9 \xe9"), "Ã© é");
        assert_eq!(flavor.decode(b"\xe9\x10\x07\x7f\xc3\xa9"), "é缇é");
        assert_eq!(flavor.decode(b"\xe9\x10\x07"), "é…\u{7}");
    }
}

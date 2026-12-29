use crate::version::GameVersion;
use jomini::{
    binary::{
        BinaryFlavor, BinaryFormat, BinaryFormatContext, FailedResolveStrategy, LexemeId,
        PdxVisitor, TokenResolver,
    },
    BinarySourceExt, Encoding, Error, Utf8Encoding,
};
use serde::de::Error as _;
use std::borrow::Cow;

/// The encoding and the number formats of HoI4 data: UTF-8 text without
/// `$NAME$` macro parameters, which the syntax parser of jomini reads too.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub struct Hoi4Flavor;

impl Hoi4Flavor {
    pub(crate) fn decode_legacy_f32(raw: [u8; 4]) -> f32 {
        i32::from_le_bytes(raw) as f32 / 1_000.0
    }
    pub(crate) fn decode_modern_f64(raw: [u8; 8]) -> f64 {
        i64::from_le_bytes(raw) as f64 / 100_000.0
    }
    pub(crate) fn decode_f64(raw: [u8; 8]) -> f64 {
        let val = i64::from_le_bytes(raw) as f64 / 32768.0;
        (val * 100_000.0).floor() / 100_000.0
    }
}

impl Encoding for Hoi4Flavor {
    fn decode<'a>(&self, data: &'a [u8]) -> Cow<'a, str> {
        Utf8Encoding::decode(data)
    }
}

/// HoI4 text has no `$NAME$` macro parameters.
impl jomini::text::TextFlavor for Hoi4Flavor {
    fn macros(&self) -> bool {
        false
    }
}
impl BinaryFlavor for Hoi4Flavor {
    fn visit_f32(&self, data: [u8; 4]) -> f32 {
        Self::decode_legacy_f32(data)
    }
    fn visit_f64(&self, data: [u8; 8]) -> f64 {
        Self::decode_f64(data)
    }
}

/// Binary format shared by HOI4 deserialization and melting.
///
/// HOI4 1.17 changed the binary type `F32` from four to eight bytes. Nothing in
/// the number itself tells its size, so this format remembers the game version
/// from the start of the save. An `F32` before a readable version is an error,
/// because reading the wrong size gives wrong values and no error.
///
/// `save_version` is not reliable, because a mod can set its own: The New Order
/// has 7 and Kaiserreich 171, where the game has 33.
pub struct Hoi4BinaryFormat<R> {
    resolver: R,
    failed_resolve_strategy: FailedResolveStrategy,
    is_at_version: bool,
    game_version: Option<GameVersion>,
}

impl<R: TokenResolver> Hoi4BinaryFormat<R> {
    /// Create a format that ignores unknown keys, because each version of the
    /// game can add some. An unknown token in the place of a value is read as
    /// the text `__internal_identifier_ignore`.
    pub fn new(resolver: R) -> Self {
        Self {
            resolver,
            failed_resolve_strategy: FailedResolveStrategy::Ignore,
            is_at_version: false,
            game_version: None,
        }
    }
    pub fn with_failed_resolve_strategy(mut self, strategy: FailedResolveStrategy) -> Self {
        self.failed_resolve_strategy = strategy;
        self
    }
    pub(crate) fn modern_f32(&self) -> Result<bool, Error> {
        let version = self.game_version.ok_or_else(|| {
            Error::custom("the save has no game version that tells the size of its numbers")
        })?;
        Ok(version >= GameVersion::new(1, 17))
    }

    pub(crate) fn observe_key(&mut self, id: u16) {
        self.is_at_version =
            self.game_version.is_none() && self.resolver.resolve(id) == Some("version");
    }

    pub(crate) fn observe_text(&mut self, text: &[u8]) {
        if std::mem::take(&mut self.is_at_version) {
            self.game_version = std::str::from_utf8(text).ok().and_then(|x| x.parse().ok());
        }
    }

    fn resolve<'de, V: PdxVisitor<'de>>(&self, id: u16, visitor: V) -> Result<V::Value, Error> {
        match self.resolver.resolve(id) {
            Some(value) => visitor.visit_str(value),
            None => match self.failed_resolve_strategy {
                FailedResolveStrategy::Error => {
                    Err(Error::custom(format!("unknown field token 0x{id:x}")))
                }
                FailedResolveStrategy::Stringify => visitor.visit_string(format!("0x{id:x}")),
                FailedResolveStrategy::Ignore => {
                    visitor.visit_borrowed_str("__internal_identifier_ignore")
                }
            },
        }
    }

    fn dispatch<'de, V: PdxVisitor<'de>>(
        cx: &mut BinaryFormatContext<'_, 'de, Self>,
        id: LexemeId,
        visitor: V,
    ) -> Result<V::Value, Error> {
        match id {
            LexemeId::QUOTED | LexemeId::UNQUOTED => {
                let (format, source) = cx.parts();
                let data = source.read_bstr()?;
                format.observe_text(data);
                match format.decode_scalar(data) {
                    Cow::Borrowed(x) => visitor.visit_str(x),
                    Cow::Owned(x) => visitor.visit_string(x),
                }
            }
            LexemeId::U32 => visitor.visit_u32(u32::from_le_bytes(*cx.source().take::<4>()?)),
            LexemeId::U64 => visitor.visit_u64(u64::from_le_bytes(*cx.source().take::<8>()?)),
            LexemeId::I32 => visitor.visit_i32(i32::from_le_bytes(*cx.source().take::<4>()?)),
            LexemeId::I64 => visitor.visit_i64(i64::from_le_bytes(*cx.source().take::<8>()?)),
            LexemeId::BOOL => visitor.visit_bool(cx.source().take::<1>()?[0] != 0),
            LexemeId::F32 => {
                if cx.format().modern_f32()? {
                    visitor.visit_f64(Hoi4Flavor::decode_modern_f64(*cx.source().take::<8>()?))
                } else {
                    visitor.visit_f32(Hoi4Flavor::decode_legacy_f32(*cx.source().take::<4>()?))
                }
            }
            LexemeId::F64 => visitor.visit_f64(Hoi4Flavor::decode_f64(*cx.source().take::<8>()?)),
            LexemeId::OPEN => cx.visit_open_seq(visitor),
            LexemeId::CLOSE | LexemeId::EQUAL => Err(Error::custom("unexpected structural token")),
            LexemeId(id) => cx.format().resolve(id, visitor),
        }
    }
}

impl<R: TokenResolver> BinaryFormat for Hoi4BinaryFormat<R> {
    fn decode_scalar<'a>(&self, data: &'a [u8]) -> Cow<'a, str> {
        Utf8Encoding::decode(data)
    }
    fn on_key(&mut self, id: LexemeId) {
        self.observe_key(id.0);
    }
    fn skip_value(cx: &mut BinaryFormatContext<'_, '_, Self>) -> Result<(), Error> {
        let id = cx.source().read_lexeme_id()?;
        match id {
            LexemeId::OPEN => {
                let mut depth = 1;
                while depth != 0 {
                    match cx.source().read_lexeme_id()? {
                        LexemeId::OPEN => depth += 1,
                        LexemeId::CLOSE => depth -= 1,
                        LexemeId::QUOTED | LexemeId::UNQUOTED => {
                            cx.source().read_bstr()?;
                        }
                        LexemeId::I32 | LexemeId::U32 => {
                            cx.source().take::<4>()?;
                        }
                        LexemeId::F32 => {
                            if cx.format().modern_f32()? {
                                cx.source().take::<8>()?;
                            } else {
                                cx.source().take::<4>()?;
                            }
                        }
                        LexemeId::I64 | LexemeId::U64 | LexemeId::F64 => {
                            cx.source().take::<8>()?;
                        }
                        LexemeId::BOOL => {
                            cx.source().take::<1>()?;
                        }
                        _ => {}
                    }
                }
            }
            LexemeId::QUOTED | LexemeId::UNQUOTED => {
                let (format, source) = cx.parts();
                format.observe_text(source.read_bstr()?);
            }
            LexemeId::I32 | LexemeId::U32 => {
                cx.source().take::<4>()?;
            }
            LexemeId::F32 => {
                if cx.format().modern_f32()? {
                    cx.source().take::<8>()?;
                } else {
                    cx.source().take::<4>()?;
                }
            }
            LexemeId::I64 | LexemeId::U64 | LexemeId::F64 => {
                cx.source().take::<8>()?;
            }
            LexemeId::BOOL => {
                cx.source().take::<1>()?;
            }
            _ => {}
        }
        Ok(())
    }
    fn deserialize_identifier<'de, V: PdxVisitor<'de>>(
        cx: &mut BinaryFormatContext<'_, 'de, Self>,
        visitor: V,
    ) -> Result<V::Value, Error> {
        let id = cx.source().read_lexeme_id()?;
        Self::dispatch(cx, id, visitor)
    }
    fn deserialize_str<'de, V: PdxVisitor<'de>>(
        cx: &mut BinaryFormatContext<'_, 'de, Self>,
        visitor: V,
    ) -> Result<V::Value, Error> {
        let id = cx.source().read_lexeme_id()?;
        Self::dispatch(cx, id, visitor)
    }
    fn deserialize_any<'de, V: PdxVisitor<'de>>(
        cx: &mut BinaryFormatContext<'_, 'de, Self>,
        visitor: V,
    ) -> Result<V::Value, Error> {
        let id = cx.source().read_lexeme_id()?;
        Self::dispatch(cx, id, visitor)
    }
}

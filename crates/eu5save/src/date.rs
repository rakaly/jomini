use arena_serde::ArenaDeserialize;
use jomini::common::{DateError, DateFormat, PdsDate, PdsDateFormatter, RawDate};
use serde::{
    Deserialize, Deserializer, Serialize, Serializer,
    de::{self, SeqAccess, Unexpected, Visitor, value::SeqAccessDeserializer},
};
use std::fmt::{self, Debug};

/// A date in EU5 format
///
/// All years are common years (i.e. no leap years).
///
/// In-game hours are between 08:00 and 19:00, inclusive. Hours are serialized
/// in save files with the hour divided by 2 and added to 8. This means only
/// even hour components (0, 2, 4, 6, ..., 22) are valid in the game format.
///
/// Some examples of how in-game hours are serialized in the game format.
///
/// - 08:00 → no hour component
/// - 09:00 → hour component 2  
/// - 10:00 → hour component 4
/// - 11:00 → hour component 6
/// - 19:00 → hour component 22
///
/// ```
/// # use eu5save::Eu5Date;
/// # use jomini::common::PdsDate;
///
/// let test_cases = [
///     ("1444.11.11", "1444-11-11T08"),      // 08:00 in-game
///     ("1444.11.11.2", "1444-11-11T09"),    // 09:00 in-game  
///     ("1444.11.11.4", "1444-11-11T10"),    // 10:00 in-game
///     ("1444.11.11.22", "1444-11-11T19"),   // 19:00 in-game
/// ];
///
/// for (input, expected_iso) in test_cases {
///     let date = Eu5Date::parse(input).unwrap();
///     assert_eq!(date.iso_8601().to_string(), expected_iso);
/// }
/// ```
///
/// The game format is for roundtrip compatibility with the game.
///
/// ```
/// # use eu5save::Eu5Date;
/// # use jomini::common::PdsDate;
///
/// let test_cases = [
///     ("1444.11.11", 8),       // 08:00 in-game
///     ("1444.11.11.2", 9),     // 09:00 in-game
///     ("1444.11.11.4", 10),    // 10:00 in-game
///     ("1444.11.11.22", 19),   // 19:00 in-game
/// ];
///
/// for (input, expected_hour) in test_cases {
///     let date = Eu5Date::parse(input).unwrap();
///     assert_eq!(date.hour(), expected_hour);
///     // Game format preserves original input
///     assert_eq!(date.game_fmt().to_string(), input);
///     // Roundtrip equivalence
///     let roundtrip = Eu5Date::parse(date.game_fmt().to_string()).unwrap();
///     assert_eq!(date, roundtrip);
/// }
/// ```
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Eu5Date {
    raw: RawDate,
}

impl Debug for Eu5Date {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "Eu5Date({})", self.game_fmt())
    }
}

impl Eu5Date {
    fn from_raw(raw: RawDate) -> Option<Self> {
        const DAYS_PER_MONTH: [u8; 13] = [0, 31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31];
        let days = DAYS_PER_MONTH[usize::from(raw.month())];
        if raw.day() > days {
            return None;
        }

        // Modded saves can contain hour 23. This seems non-sensical, so we just clamp it.
        let raw = match raw.hour() {
            23 => RawDate::from_ymdh(raw.year(), raw.month(), raw.day(), 22),
            0..=22 => raw,
            _ => return None,
        };

        Some(Self { raw })
    }

    #[inline]
    pub fn parse<T: AsRef<[u8]>>(s: T) -> Result<Self, DateError> {
        let date = RawDate::parse(s)?;
        Self::from_raw(date).ok_or(DateError)
    }

    /// Parses the ISO 8601 form that [`PdsDate::iso_8601`] writes, with the
    /// in-game hour from `T08` to `T19`. The ISO form can't show the odd
    /// hours of the game format, which the game doesn't write: the date
    /// read back from one has the even hour below it.
    ///
    /// ```
    /// use eu5save::Eu5Date;
    /// use jomini::common::PdsDate;
    ///
    /// let date = Eu5Date::parse_iso_8601("1444-11-11T09").unwrap();
    /// assert_eq!(date, Eu5Date::parse("1444.11.11.2").unwrap());
    /// assert!(Eu5Date::parse_iso_8601("1444-11-11T07").is_err());
    /// assert!(Eu5Date::parse_iso_8601("1444-11-11").is_err());
    /// ```
    pub fn parse_iso_8601<T: AsRef<[u8]>>(s: T) -> Result<Self, DateError> {
        let iso = RawDate::parse_iso_8601(s)?;
        // A raw date stores the ISO hour plus one, so 08:00 is 9.
        let hour = iso.hour().checked_sub(9).filter(|&hour| hour <= 11);
        hour.and_then(|hour| RawDate::from_ymdh_opt(iso.year(), iso.month(), iso.day(), hour * 2))
            .and_then(Self::from_raw)
            .ok_or(DateError)
    }

    #[inline]
    pub fn from_binary(s: i32) -> Option<Self> {
        RawDate::from_binary(s).and_then(Self::from_raw)
    }

    /// The date from the parts that binary serde formats hold: the year,
    /// month, day, and hour as the save writes them.
    fn from_parts<E: de::Error>(parts: (i16, u8, u8, u8)) -> Result<Self, E> {
        let (year, month, day, hour) = parts;
        RawDate::from_ymdh_opt(year, month, day, hour)
            .and_then(Self::from_raw)
            .ok_or_else(|| E::custom(format_args!("invalid date: {parts:?}")))
    }

    #[inline]
    pub fn from_binary_heuristic(s: i32) -> Option<Self> {
        let date = RawDate::from_binary(s)?;
        if date.hour() % 2 == 1 {
            return None;
        }

        if date.year() <= -100 {
            return None;
        }

        Self::from_raw(date)
    }

    #[inline]
    pub fn hour(&self) -> u8 {
        // Convert game format hour component to in-game hour
        // Game format: 0 = 08:00, 2 = 09:00, 4 = 10:00, ..., 22 = 19:00
        self.raw.hour() / 2 + 8
    }

    /// Create a date at 08:00 from its year, month, and day.
    ///
    /// Returns `None` if the date does not exist. Years have no leap day.
    ///
    /// ```
    /// use eu5save::Eu5Date;
    /// use jomini::common::PdsDate;
    ///
    /// let date = Eu5Date::from_ymd_opt(1337, 4, 1).unwrap();
    /// assert_eq!(date.game_fmt().to_string(), "1337.4.1");
    /// assert!(Eu5Date::from_ymd_opt(1337, 2, 29).is_none());
    /// assert!(Eu5Date::from_ymd_opt(1337, 13, 1).is_none());
    /// ```
    #[inline]
    pub fn from_ymd_opt(year: i16, month: u8, day: u8) -> Option<Self> {
        if month == 0 || month > 12 || day == 0 {
            return None;
        }
        Self::from_raw(RawDate::from_ymdh(year, month, day, 0))
    }

    /// The same date with the hour set to 08:00.
    ///
    /// Two events on the same day compare equal after this, so a timeline can
    /// step by whole days.
    #[inline]
    pub fn start_of_day(&self) -> Self {
        Self {
            raw: RawDate::from_ymdh(self.raw.year(), self.raw.month(), self.raw.day(), 0),
        }
    }

    /// The number of days from this date to `other`. Negative if `other` is
    /// earlier. The hour is ignored.
    ///
    /// ```
    /// use eu5save::Eu5Date;
    ///
    /// let start = Eu5Date::from_ymd_opt(1337, 4, 1).unwrap();
    /// let later = Eu5Date::from_ymd_opt(1338, 4, 1).unwrap();
    /// assert_eq!(start.days_until(&later), 365);
    /// assert_eq!(later.days_until(&start), -365);
    /// ```
    #[inline]
    pub fn days_until(&self, other: &Self) -> i32 {
        self.day_number().days_until(&other.day_number())
    }

    /// The date that is `days` after this date, at 08:00. A negative count
    /// gives an earlier date.
    ///
    /// ```
    /// use eu5save::Eu5Date;
    /// use jomini::common::PdsDate;
    ///
    /// let date = Eu5Date::from_ymd_opt(1337, 12, 31).unwrap();
    /// assert_eq!(date.add_days(1).game_fmt().to_string(), "1338.1.1");
    /// assert_eq!(date.add_days(-31).game_fmt().to_string(), "1337.11.30");
    /// ```
    #[inline]
    pub fn add_days(&self, days: i32) -> Self {
        let date = self.day_number().add_days(days);
        Self::from_ymd_opt(date.year(), date.month(), date.day())
            .expect("a jomini date is a valid EU5 date")
    }

    /// The date as a plain jomini date, which owns the day arithmetic.
    #[inline]
    fn day_number(&self) -> jomini::common::Date {
        jomini::common::Date::from_ymd(self.raw.year(), self.raw.month(), self.raw.day())
    }

    /// Format only the date components (year, month, day) without hour
    pub fn date_fmt(&self) -> PdsDateFormatter {
        let date_only_raw =
            RawDate::from_ymdh(self.raw.year(), self.raw.month(), self.raw.day(), 0);
        PdsDateFormatter::new(date_only_raw, DateFormat::Iso8601)
    }
}

impl PdsDate for Eu5Date {
    #[inline]
    fn year(&self) -> i16 {
        self.raw.year()
    }

    #[inline]
    fn month(&self) -> u8 {
        self.raw.month()
    }

    #[inline]
    fn day(&self) -> u8 {
        self.raw.day()
    }

    fn iso_8601(&self) -> PdsDateFormatter {
        // Use the same conversion as the hour() method, but add 1 for ISO formatter
        // (ISO formatter shows hour-1, so we need hour+1 to get the right output)
        let in_game_hour = self.hour() + 1;
        let iso_raw = RawDate::from_ymdh(
            self.raw.year(),
            self.raw.month(),
            self.raw.day(),
            in_game_hour,
        );

        PdsDateFormatter::new(iso_raw, DateFormat::Iso8601)
    }

    fn game_fmt(&self) -> PdsDateFormatter {
        // We store the game format internally, so just use it directly
        PdsDateFormatter::new(self.raw, DateFormat::DotShort)
    }
}

/// Human-readable formats such as JSON get the ISO 8601 string, and read it,
/// the game's text, or the game's binary number back. Other formats such as
/// postcard get the year, month, day, and hour as the save writes them.
impl Serialize for Eu5Date {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        if serializer.is_human_readable() {
            serializer.collect_str(&self.iso_8601())
        } else {
            let raw = self.raw;
            (raw.year(), raw.month(), raw.day(), raw.hour()).serialize(serializer)
        }
    }
}

struct DateVisitor;

impl<'de> Visitor<'de> for DateVisitor {
    type Value = Eu5Date;

    fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
        formatter.write_str("a date")
    }

    fn visit_i32<E: de::Error>(self, v: i32) -> Result<Self::Value, E> {
        Eu5Date::from_binary(v).ok_or_else(|| E::invalid_value(Unexpected::Signed(v.into()), &self))
    }

    fn visit_str<E: de::Error>(self, v: &str) -> Result<Self::Value, E> {
        Eu5Date::parse(v)
            .or_else(|_| Eu5Date::parse_iso_8601(v))
            .map_err(|_| E::invalid_value(Unexpected::Str(v), &self))
    }

    /// The parts tuple can still arrive here from a format that isn't human
    /// readable: serde buffers flattened fields and untagged or internally
    /// tagged enums, and the buffer says it is.
    fn visit_seq<A: SeqAccess<'de>>(self, seq: A) -> Result<Self::Value, A::Error> {
        Eu5Date::from_parts(Deserialize::deserialize(SeqAccessDeserializer::new(seq))?)
    }
}

impl<'de> Deserialize<'de> for Eu5Date {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        if deserializer.is_human_readable() {
            deserializer.deserialize_any(DateVisitor)
        } else {
            Eu5Date::from_parts(Deserialize::deserialize(deserializer)?)
        }
    }
}

impl<'bump> ArenaDeserialize<'bump> for Eu5Date {
    fn deserialize_in_arena<'de, D>(
        deserializer: D,
        _allocator: &'bump arena_serde::Arena,
    ) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        // Eu5Date doesn't need arena allocation, so we can just use the standard deserializer
        Self::deserialize(deserializer)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_date_fmt() {
        let test_cases = [
            ("1444.11.11", "1444-11-11"),    // No hour component
            ("1444.11.11.2", "1444-11-11"),  // 09:00 in-game -> date only
            ("1444.11.11.4", "1444-11-11"),  // 10:00 in-game -> date only
            ("1444.11.11.22", "1444-11-11"), // 19:00 in-game -> date only
            ("1500.1.1", "1500-01-01"),      // Single digit month/day
            ("1500.12.31", "1500-12-31"),    // End of year
        ];

        for (input, expected_date_fmt) in test_cases {
            let date = Eu5Date::parse(input).unwrap();
            assert_eq!(
                date.date_fmt().to_string(),
                expected_date_fmt,
                "date_fmt() for input '{}' should return '{}'",
                input,
                expected_date_fmt
            );
        }
    }

    #[test]
    fn test_date_fmt_vs_game_fmt() {
        let test_cases = [
            ("1444.11.11", "1444.11.11"),
            ("1444.11.11.2", "1444.11.11.2"),
            ("1444.11.11.4", "1444.11.11.4"),
            ("1444.11.11.22", "1444.11.11.22"),
        ];

        for (input, expected_game_fmt) in test_cases {
            let date = Eu5Date::parse(input).unwrap();
            let date_only = date.date_fmt().to_string();
            let game_full = date.game_fmt().to_string();

            // date_fmt should always strip hour component
            assert_eq!(date_only, "1444-11-11");
            // game_fmt should preserve original format
            assert_eq!(game_full, expected_game_fmt);
        }
    }

    #[test]
    fn test_date_clamps_obsolete_hour() {
        let date = Eu5Date::from_binary(58223375).unwrap();
        assert_eq!(date.game_fmt().to_string(), "1646.7.3.22");

        let invalid = RawDate::from_ymdh(1646, 7, 3, 24);
        assert!(Eu5Date::from_raw(invalid).is_none());

        let odd = Eu5Date::parse("1444.11.11.3").unwrap();
        assert_eq!(odd.game_fmt().to_string(), "1444.11.11.3");
    }

    #[test]
    fn test_serde_round_trips() {
        // Serde buffers the fields of an internally tagged enum,
        // which hides whether the format is human readable.
        #[derive(Debug, PartialEq, serde::Serialize, serde::Deserialize)]
        #[serde(tag = "kind")]
        enum Tagged {
            Event { date: Eu5Date },
        }

        for year in [i16::MIN, -58, 1337, i16::MAX] {
            for hour in (0..=22).step_by(2) {
                let raw = RawDate::from_ymdh(year, 12, 31, hour);
                let date = Eu5Date::from_raw(raw).unwrap();
                let json = serde_json::to_string(&date).unwrap();
                assert_eq!(serde_json::from_str::<Eu5Date>(&json).unwrap(), date);
                let bytes = postcard::to_allocvec(&date).unwrap();
                assert_eq!(postcard::from_bytes::<Eu5Date>(&bytes).unwrap(), date);
                let mut cbor = Vec::new();
                ciborium::into_writer(&Tagged::Event { date }, &mut cbor).unwrap();
                let tagged: Tagged = ciborium::from_reader(cbor.as_slice()).unwrap();
                assert_eq!(tagged, Tagged::Event { date });
            }
        }
    }

    #[test]
    fn test_serde_forms() {
        let date = Eu5Date::parse("1444.11.11.22").unwrap();
        assert_eq!(serde_json::to_string(&date).unwrap(), r#""1444-11-11T19""#);
        assert_eq!(
            postcard::to_allocvec(&date).unwrap(),
            [0xc8, 0x16, 11, 11, 22]
        );
        assert_eq!(
            serde_json::from_str::<Eu5Date>(r#""1444.11.11.22""#).unwrap(),
            date
        );
    }
}

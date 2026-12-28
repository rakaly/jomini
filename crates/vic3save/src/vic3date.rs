use arena_serde::{Arena, ArenaDeserialize};
pub use jomini::common::PdsDate;
use jomini::common::{Date, DateError, DateFormat, PdsDateFormatter, RawDate};
use serde::{
    Deserialize, Deserializer, Serialize, Serializer,
    de::{self, SeqAccess, Unexpected, Visitor, value::SeqAccessDeserializer},
};
use std::fmt;
use std::str::FromStr;

const DAYS_PER_MONTH: [u8; 13] = [0, 31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31];

/// A date without a time component
///
/// See [RawDate] for additional date / time commentary
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Vic3Date {
    raw: RawDate,
}

impl std::fmt::Debug for Vic3Date {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "Date {}", self.game_fmt())
    }
}

impl Vic3Date {
    fn from_raw(raw: RawDate) -> Option<Self> {
        let days = DAYS_PER_MONTH[usize::from(raw.month())];
        if raw.day() <= days && matches!(raw.hour(), 0 | 6 | 12 | 18) {
            return Some(Vic3Date { raw });
        }

        None
    }

    /// Create a raw date from individual components.
    ///
    /// Will return none for an invalid date
    pub fn from_ymdh_opt(year: i16, month: u8, day: u8, hour: u8) -> Option<Self> {
        RawDate::from_ymdh_opt(year, month, day, hour).and_then(Self::from_raw)
    }

    /// Create a raw date from individual components.
    ///
    /// Will panic on invalid dates
    pub fn from_ymdh(year: i16, month: u8, day: u8, hour: u8) -> Self {
        Self::from_ymdh_opt(year, month, day, hour).unwrap()
    }

    /// Parses a string and returns a new [`Date`] if valid. The expected
    /// format is either YYYY.MM.DD or a number representing of the equivalent
    /// binary representation.
    ///
    /// ```
    /// use vic3save::{Vic3Date, PdsDate};
    /// let date = Vic3Date::parse("1836.2.3.6").expect("to parse date");
    /// assert_eq!(date.year(), 1836);
    /// assert_eq!(date.month(), 2);
    /// assert_eq!(date.day(), 3);
    /// assert_eq!(date.hour(), 6);
    /// ```
    pub fn parse<T: AsRef<[u8]>>(s: T) -> Result<Self, DateError> {
        let date = RawDate::parse(s)?;
        Self::from_raw(date).ok_or(DateError)
    }

    /// Parses the ISO 8601 form that [`PdsDate::iso_8601`] writes, which
    /// always has an hour.
    ///
    /// ```
    /// use vic3save::Vic3Date;
    /// let date = Vic3Date::parse_iso_8601("1836-02-03T06").unwrap();
    /// assert_eq!(date, Vic3Date::from_ymdh(1836, 2, 3, 6));
    /// assert!(Vic3Date::parse_iso_8601("1836-02-03T07").is_err());
    /// assert!(Vic3Date::parse_iso_8601("1836-02-03").is_err());
    /// ```
    pub fn parse_iso_8601<T: AsRef<[u8]>>(s: T) -> Result<Self, DateError> {
        let iso = RawDate::parse_iso_8601(s)?;
        // A raw date stores the ISO hour plus one, and zero when there is none.
        let hour = iso.hour().checked_sub(1).ok_or(DateError)?;
        Self::from_ymdh_opt(iso.year(), iso.month(), iso.day(), hour).ok_or(DateError)
    }

    /// The date from the parts that binary serde formats hold.
    fn from_parts<E: de::Error>(parts: (i16, u8, u8, u8)) -> Result<Self, E> {
        let (year, month, day, hour) = parts;
        Self::from_ymdh_opt(year, month, day, hour)
            .ok_or_else(|| E::custom(format_args!("invalid date: {parts:?}")))
    }

    /// Decodes a date from a number that had been parsed from binary data
    pub fn from_binary(s: i32) -> Option<Self> {
        RawDate::from_binary(s).and_then(Self::from_raw)
    }

    /// Decodes a date from a number that had been parsed from binary data with the
    /// added check that the date is not too far fetched. This function is useful
    /// when working with binary data and it's not clear with an encountered integer
    /// is supposed to represent a date or a number.
    ///
    /// ```
    /// use vic3save::{Vic3Date, PdsDate};
    /// let date = Vic3Date::from_binary_heuristic(43808760).expect("to parse date");
    /// assert_eq!(date.game_fmt().to_string(), String::from("1.1.1"));
    /// ```
    pub fn from_binary_heuristic(s: i32) -> Option<Self> {
        RawDate::from_binary(s).and_then(|x| {
            if x.year() > 1700 || (x.year() == 1 && x.month() == 1 && x.day() == 1 && !x.has_hour())
            {
                Self::from_raw(x)
            } else {
                None
            }
        })
    }

    /// Date hour. Can be 0, 6, 12, or 18.
    pub fn hour(&self) -> u8 {
        self.raw.hour()
    }

    pub fn add_days(self, days: i32) -> Vic3Date {
        let new_date = Date::from_ymd(self.year(), self.month(), self.day()).add_days(days);
        Self::from_ymdh(
            new_date.year(),
            new_date.month(),
            new_date.day(),
            self.hour(),
        )
    }

    pub fn days_until(self, other: &Vic3Date) -> i32 {
        let self_date = Date::from_ymd(self.year(), self.month(), self.day());
        let other_date = Date::from_ymd(other.year(), other.month(), other.day());
        self_date.days_until(&other_date)
    }
}

impl PdsDate for Vic3Date {
    /// Year of the date
    ///
    /// ```
    /// use vic3save::{Vic3Date, PdsDate};
    /// let date = Vic3Date::from_ymdh(1936, 2, 3, 0);
    /// assert_eq!(date.year(), 1936);
    /// ```
    fn year(&self) -> i16 {
        self.raw.year()
    }

    /// Month of the date
    ///
    /// ```
    /// use vic3save::{Vic3Date, PdsDate};
    /// let date = Vic3Date::from_ymdh(1936, 2, 3, 0);
    /// assert_eq!(date.month(), 2);
    /// ```
    fn month(&self) -> u8 {
        self.raw.month()
    }

    /// Day of the date
    ///
    /// ```
    /// use vic3save::{Vic3Date, PdsDate};
    /// let date = Vic3Date::from_ymdh(1936, 2, 3, 0);
    /// assert_eq!(date.day(), 3);
    /// ```
    fn day(&self) -> u8 {
        self.raw.day()
    }

    /// Formats a date in the ISO 8601 format: YYYY-MM-DD
    ///
    /// ```
    /// use vic3save::{Vic3Date, PdsDate};
    /// let date = Vic3Date::from_ymdh(1936, 2, 3, 0);
    /// assert_eq!(date.iso_8601().to_string(), String::from("1936-02-03T00"));
    ///
    /// let date = Vic3Date::from_ymdh(1936, 2, 3, 6);
    /// assert_eq!(date.iso_8601().to_string(), String::from("1936-02-03T06"));
    /// ```
    fn iso_8601(&self) -> PdsDateFormatter {
        let new = RawDate::from_ymdh(self.year(), self.month(), self.day(), self.hour() + 1);
        PdsDateFormatter::new(new, DateFormat::Iso8601)
    }

    /// Formats a date in the game format: Y.M.D
    ///
    /// ```
    /// use vic3save::{Vic3Date, PdsDate};
    /// let date = Vic3Date::from_ymdh(1936, 2, 3, 0);
    /// assert_eq!(date.game_fmt().to_string(), String::from("1936.2.3"));
    ///
    /// let date = Vic3Date::from_ymdh(1936, 2, 3, 6);
    /// assert_eq!(date.game_fmt().to_string(), String::from("1936.2.3.6"));
    /// ```
    fn game_fmt(&self) -> PdsDateFormatter {
        PdsDateFormatter::new(self.raw, DateFormat::DotShort)
    }
}

impl FromStr for Vic3Date {
    type Err = DateError;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        Self::parse(s.as_bytes())
    }
}

impl Serialize for Vic3Date {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        if serializer.is_human_readable() {
            serializer.collect_str(&self.iso_8601())
        } else {
            (self.year(), self.month(), self.day(), self.hour()).serialize(serializer)
        }
    }
}

/// Out of line, so that the game text parse, which save files need, stays
/// inlined into `visit_str`.
#[cold]
#[inline(never)]
fn parse_iso_or_fail<E: de::Error>(v: &str) -> Result<Vic3Date, E> {
    Vic3Date::parse_iso_8601(v).map_err(|_| E::invalid_value(Unexpected::Str(v), &DateVisitor))
}

struct DateVisitor;

impl<'de> Visitor<'de> for DateVisitor {
    type Value = Vic3Date;

    fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
        formatter.write_str("a date")
    }

    fn visit_i32<E: de::Error>(self, v: i32) -> Result<Self::Value, E> {
        Vic3Date::from_binary(v)
            .ok_or_else(|| E::invalid_value(Unexpected::Signed(v.into()), &self))
    }

    fn visit_str<E: de::Error>(self, v: &str) -> Result<Self::Value, E> {
        match Vic3Date::parse(v) {
            Ok(date) => Ok(date),
            Err(_) => parse_iso_or_fail(v),
        }
    }

    /// The parts tuple can still arrive here from a format that isn't human
    /// readable: serde buffers flattened fields and untagged or internally
    /// tagged enums, and the buffer says it is.
    fn visit_seq<A: SeqAccess<'de>>(self, seq: A) -> Result<Self::Value, A::Error> {
        Vic3Date::from_parts(Deserialize::deserialize(SeqAccessDeserializer::new(seq))?)
    }
}

impl<'de> Deserialize<'de> for Vic3Date {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        if deserializer.is_human_readable() {
            deserializer.deserialize_any(DateVisitor)
        } else {
            Vic3Date::from_parts(Deserialize::deserialize(deserializer)?)
        }
    }
}

impl<'bump> ArenaDeserialize<'bump> for Vic3Date {
    fn deserialize_in_arena<'de, D: Deserializer<'de>>(
        deserializer: D,
        _: &'bump Arena,
    ) -> Result<Self, D::Error> {
        Self::deserialize(deserializer)
    }
}

#[cfg(test)]
mod tests {
    use crate::{PdsDate, Vic3Date};
    use serde::Deserialize;
    use serde::de::value::{Error, SeqDeserializer, StrDeserializer};
    #[test]
    fn test_date_arithmetic() {
        assert_eq!(
            Vic3Date::from_ymdh(1836, 1, 1, 0).add_days(364),
            Vic3Date::from_ymdh(1836, 12, 31, 0)
        );
        assert_eq!(
            Vic3Date::from_ymdh(1836, 1, 1, 0).add_days(365),
            Vic3Date::from_ymdh(1837, 1, 1, 0)
        );
        assert_eq!(
            Vic3Date::from_ymdh(1837, 12, 31, 0).add_days(1),
            Vic3Date::from_ymdh(1838, 1, 1, 0)
        );
        assert_eq!(
            Vic3Date::from_ymdh(1837, 12, 31, 0).add_days(32),
            Vic3Date::from_ymdh(1838, 2, 1, 0)
        );
        let base = Vic3Date::from_ymdh(1837, 6, 25, 0);
        assert_eq!(base.add_days(3), Vic3Date::from_ymdh(1837, 6, 28, 0));
        assert_eq!(base.add_days(8), Vic3Date::from_ymdh(1837, 7, 3, 0));
        assert_eq!(base.add_days(61), Vic3Date::from_ymdh(1837, 8, 25, 0));
        assert_eq!(base.add_days(365), Vic3Date::from_ymdh(1838, 6, 25, 0));
    }
    #[test]
    fn test_days_until() {
        let base = Vic3Date::from_ymdh(1837, 6, 25, 0);
        assert_eq!(base.days_until(&Vic3Date::from_ymdh(1837, 6, 26, 0)), 1);
        assert_eq!(base.days_until(&Vic3Date::from_ymdh(1838, 6, 25, 0)), 365);
        assert_eq!(base.days_until(&base), 0);
    }

    #[test]
    fn test_serde_round_trips() {
        for year in [i16::MIN, -58, 1836, i16::MAX] {
            for hour in [0, 6, 12, 18] {
                let date = Vic3Date::from_ymdh(year, 12, 31, hour);
                let text = date.iso_8601().to_string();
                assert_eq!(
                    Vic3Date::deserialize(StrDeserializer::<Error>::new(&text)),
                    Ok(date)
                );
                let parts = [year.into(), 12, 31, hour.into()];
                let parts = SeqDeserializer::<_, Error>::new(parts.into_iter());
                assert_eq!(Vic3Date::deserialize(parts), Ok(date));
            }
        }
    }

    #[test]
    fn test_serde_forms() {
        let date = Vic3Date::from_ymdh(1836, 1, 1, 6);
        let text = StrDeserializer::<Error>::new("1836.1.1.6");
        assert_eq!(Vic3Date::deserialize(text), Ok(date));
        // See `DateVisitor::visit_seq`.
        let parts = SeqDeserializer::<_, Error>::new([1836, 1, 1, 6].into_iter());
        assert_eq!(Vic3Date::deserialize(parts), Ok(date));
    }
}

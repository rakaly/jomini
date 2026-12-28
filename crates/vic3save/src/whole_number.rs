use jomini::Scalar;
use serde::{
    Deserialize, Deserializer,
    de::{self, Unexpected, Visitor},
};
use std::fmt;

/// A count, like people or votes, that reads the same from text and binary.
///
/// Binary saves store counts and fixed-point numbers as the same type, so only
/// the field tells them apart. A count that is read as an `f64` or an integer
/// is 100,000 times too small. Use this type for a field that the game writes
/// without a decimal point in its text saves.
///
/// Older versions of the melter wrote some counts as fixed-point numbers, like
/// `7.19864` for 719,864 people. A number with a decimal point is read as such.
/// A melted count that is a multiple of 100,000 has no decimal point, so it
/// can't be told apart and stays too small.
///
/// It is not for fixed-point numbers that happen to be whole, like `prestige`
/// and the values of `trend_population`.
///
/// ```
/// use std::collections::HashMap;
/// use vic3save::WholeNumber;
///
/// #[derive(serde::Deserialize)]
/// struct PopStatistics {
///     population_subsisting_workforce: WholeNumber,
///     population_by_culture: HashMap<u32, WholeNumber>,
/// }
/// ```
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Default)]
pub struct WholeNumber(pub i64);

struct WholeNumberVisitor;

impl Visitor<'_> for WholeNumberVisitor {
    type Value = WholeNumber;

    fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
        formatter.write_str("a whole number")
    }

    fn visit_i64<E: de::Error>(self, v: i64) -> Result<Self::Value, E> {
        Ok(WholeNumber(v))
    }

    fn visit_u64<E: de::Error>(self, v: u64) -> Result<Self::Value, E> {
        i64::try_from(v)
            .map(WholeNumber)
            .map_err(|_| E::invalid_value(Unexpected::Unsigned(v), &self))
    }

    /// A binary save arrives here, after the flavor has divided the number
    fn visit_f64<E: de::Error>(self, v: f64) -> Result<Self::Value, E> {
        Ok(WholeNumber((v * 100_000.0).round() as i64))
    }

    /// Text that is not an integer arrives here
    fn visit_str<E: de::Error>(self, v: &str) -> Result<Self::Value, E> {
        let number = Scalar::new(v.as_bytes())
            .to_f64()
            .map_err(|_| E::invalid_value(Unexpected::Str(v), &self))?;
        self.visit_f64(number)
    }
}

impl<'de> Deserialize<'de> for WholeNumber {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        deserializer.deserialize_i64(WholeNumberVisitor)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{BasicTokenResolver, flavor::Vic3Flavor};
    use jomini::{binary::BinaryDeserializerBuilder, text::de::from_utf8_slice};

    #[derive(Debug, Deserialize, PartialEq)]
    struct Pops {
        workforce: WholeNumber,
        votes: Vec<WholeNumber>,
    }

    #[test]
    fn test_same_number_from_both_encodings() {
        let text = from_utf8_slice(b"workforce=3914261 votes={ 0 -7 }").unwrap();

        let f64_token = |x: i64| [&[0x67, 0x01][..], &x.to_le_bytes()].concat();
        let binary = [
            &[0x00, 0x30, 0x01, 0x00][..],
            &f64_token(3914261),
            &[0x01, 0x30, 0x01, 0x00, 0x03, 0x00],
            &f64_token(0),
            &f64_token(-7),
            &[0x04, 0x00],
        ]
        .concat();
        let resolver =
            BasicTokenResolver::from_text_lines(&b"0x3000 workforce\n0x3001 votes\n"[..]).unwrap();
        let binary = BinaryDeserializerBuilder::with_flavor(Vic3Flavor::new())
            .deserialize_slice(&binary, &resolver)
            .unwrap();

        let expected = Pops {
            workforce: WholeNumber(3914261),
            votes: vec![WholeNumber(0), WholeNumber(-7)],
        };
        assert_eq!((&text, &binary), (&expected, &expected));

        let old_melt = from_utf8_slice(b"workforce=39.14261 votes={ 0 -0.00007 }").unwrap();
        assert_eq!(expected, old_melt);

        from_utf8_slice::<Pops>(b"workforce=none votes={}").unwrap_err();
    }
}

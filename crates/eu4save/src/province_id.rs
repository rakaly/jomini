use serde::{de, Deserialize, Deserializer, Serialize, Serializer};
use std::{fmt, num::TryFromIntError};

/// A province numerical identifier
///
/// ```rust
/// use eu4save::ProvinceId;
///
/// let stockholm = ProvinceId::new(1);
/// assert_eq!(stockholm, ProvinceId::from(1));
/// assert_eq!(u16::from(stockholm), 1);
/// assert_eq!(ProvinceId::try_from(1i32), Ok(stockholm));
/// assert!(ProvinceId::try_from(-1i32).is_err());
/// ```
///
/// A save keys its provinces by their negated identifier (`-1={ ... }`), so
/// deserialization accepts both signs and errors when the identifier exceeds
/// [`u16::MAX`].
#[derive(Debug, Copy, Clone, Hash, Eq, PartialEq, Default, PartialOrd, Ord)]
pub struct ProvinceId(u16);

impl ProvinceId {
    /// Create a province identifier
    #[inline]
    pub const fn new(x: u16) -> Self {
        ProvinceId(x)
    }

    /// The numerical value of the identifier
    #[inline]
    pub const fn as_u16(self) -> u16 {
        self.0
    }
}

impl From<u16> for ProvinceId {
    #[inline]
    fn from(x: u16) -> Self {
        ProvinceId::new(x)
    }
}

impl From<ProvinceId> for u16 {
    #[inline]
    fn from(x: ProvinceId) -> Self {
        x.as_u16()
    }
}

impl TryFrom<i32> for ProvinceId {
    type Error = TryFromIntError;

    /// Fails for negative identifiers and those that exceed [`u16::MAX`]
    #[inline]
    fn try_from(x: i32) -> Result<Self, Self::Error> {
        u16::try_from(x).map(ProvinceId)
    }
}

/// Serialized as the same `i32` that deserialization reads, so non
/// self-describing formats round trip
impl Serialize for ProvinceId {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        serializer.serialize_i32(i32::from(self.0))
    }
}

impl<'de> Deserialize<'de> for ProvinceId {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        let x = i32::deserialize(deserializer)?;
        u16::try_from(x.unsigned_abs())
            .map(ProvinceId)
            .map_err(|_| {
                de::Error::invalid_value(
                    de::Unexpected::Signed(i64::from(x)),
                    &"a province id between -65535 and 65535",
                )
            })
    }
}

impl fmt::Display for ProvinceId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Display::fmt(&self.0, f)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::HashMap;

    #[derive(Deserialize)]
    struct Save {
        capital: ProvinceId,
        provinces: HashMap<ProvinceId, i32>,
    }

    #[test]
    fn province_order() {
        assert!(ProvinceId::from(1) < ProvinceId::from(2));
    }

    #[test]
    fn province_from_i32() {
        assert_eq!(ProvinceId::try_from(0i32), Ok(ProvinceId::new(0)));
        assert_eq!(ProvinceId::try_from(65535i32), Ok(ProvinceId::new(65535)));
        assert!(ProvinceId::try_from(-1i32).is_err());
        assert!(ProvinceId::try_from(65536i32).is_err());
    }

    #[test]
    fn province_deserialize_negated_keys() {
        let data = b"capital=4523 provinces={ -1=10 -65535=20 }";
        let save: Save = jomini::text::de::from_windows1252_slice(data).unwrap();
        assert_eq!(save.capital, ProvinceId::new(4523));
        let mut keys: Vec<_> = save.provinces.into_keys().map(u16::from).collect();
        keys.sort_unstable();
        assert_eq!(keys, vec![1, 65535]);
    }

    #[test]
    fn province_deserialize_out_of_range() {
        for data in [
            &b"capital=65536 provinces={}"[..],
            b"capital=-65536 provinces={}",
        ] {
            let save = jomini::text::de::from_windows1252_slice::<Save>(data);
            assert!(save.is_err());
        }
    }

    #[test]
    fn province_display() {
        assert_eq!(ProvinceId::new(236).to_string(), "236");
    }
}

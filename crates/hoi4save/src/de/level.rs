use serde::{de, Deserializer};
use std::fmt;

/// Deserialize the level of a building. Older saves (for example, 1.10) write
/// a list with the health of each level.
pub fn deserialize_level<'de, D>(deserializer: D) -> Result<u32, D::Error>
where
    D: Deserializer<'de>,
{
    struct LevelVisitor;

    impl<'de> de::Visitor<'de> for LevelVisitor {
        type Value = u32;

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("a level or a list of levels")
        }

        fn visit_i32<E: de::Error>(self, v: i32) -> Result<Self::Value, E> {
            u32::try_from(v)
                .map_err(|_| E::invalid_value(de::Unexpected::Signed(i64::from(v)), &self))
        }

        fn visit_u64<E: de::Error>(self, v: u64) -> Result<Self::Value, E> {
            u32::try_from(v).map_err(|_| E::invalid_value(de::Unexpected::Unsigned(v), &self))
        }

        fn visit_seq<A>(self, mut seq: A) -> Result<Self::Value, A::Error>
        where
            A: de::SeqAccess<'de>,
        {
            let mut levels = 0;
            while seq.next_element::<de::IgnoredAny>()?.is_some() {
                levels += 1;
            }
            Ok(levels)
        }
    }

    deserializer.deserialize_u32(LevelVisitor)
}

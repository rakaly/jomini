use serde::{de, Deserialize, Deserializer};
use std::collections::HashMap;
use std::fmt;
use std::hash::Hash;
use std::marker::PhantomData;
use std::num::NonZeroU32;

/// An id that the save writes as an integer or as a quoted string. Binary
/// saves write province ids as quoted strings.
struct Id(u32);

impl<'de> Deserialize<'de> for Id {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        struct IdVisitor;

        impl de::Visitor<'_> for IdVisitor {
            type Value = Id;

            fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
                formatter.write_str("an integer id")
            }

            fn visit_i32<E: de::Error>(self, v: i32) -> Result<Self::Value, E> {
                self.visit_i64(i64::from(v))
            }

            fn visit_i64<E: de::Error>(self, v: i64) -> Result<Self::Value, E> {
                u32::try_from(v)
                    .map(Id)
                    .map_err(|_| E::invalid_value(de::Unexpected::Signed(v), &self))
            }

            fn visit_u32<E: de::Error>(self, v: u32) -> Result<Self::Value, E> {
                Ok(Id(v))
            }

            fn visit_u64<E: de::Error>(self, v: u64) -> Result<Self::Value, E> {
                u32::try_from(v)
                    .map(Id)
                    .map_err(|_| E::invalid_value(de::Unexpected::Unsigned(v), &self))
            }

            fn visit_str<E: de::Error>(self, v: &str) -> Result<Self::Value, E> {
                v.parse()
                    .map(Id)
                    .map_err(|_| E::invalid_value(de::Unexpected::Str(v), &self))
            }
        }

        deserializer.deserialize_u32(IdVisitor)
    }
}

impl Id {
    /// `None` for 0, which means no state or no province
    fn get<T: From<NonZeroU32>>(self) -> Option<T> {
        NonZeroU32::new(self.0).map(T::from)
    }
}

/// Deserialize an id. 0 becomes `None`.
pub fn deserialize_id<'de, D, T>(deserializer: D) -> Result<Option<T>, D::Error>
where
    D: Deserializer<'de>,
    T: From<NonZeroU32>,
{
    Id::deserialize(deserializer).map(Id::get)
}

/// Deserialize a list of ids, without 0
pub fn deserialize_ids<'de, D, T>(deserializer: D) -> Result<Vec<T>, D::Error>
where
    D: Deserializer<'de>,
    T: From<NonZeroU32>,
{
    let ids = Vec::<Id>::deserialize(deserializer)?;
    Ok(ids.into_iter().filter_map(Id::get).collect())
}

/// Deserialize a map with integer id keys, without 0
pub fn deserialize_id_map<'de, D, K, V>(deserializer: D) -> Result<HashMap<K, V>, D::Error>
where
    D: Deserializer<'de>,
    K: From<NonZeroU32> + Eq + Hash,
    V: Deserialize<'de>,
{
    struct IdMapVisitor<K1, V1> {
        marker: PhantomData<HashMap<K1, V1>>,
    }

    impl<'de, K1, V1> de::Visitor<'de> for IdMapVisitor<K1, V1>
    where
        K1: From<NonZeroU32> + Eq + Hash,
        V1: Deserialize<'de>,
    {
        type Value = HashMap<K1, V1>;

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("a map with integer id keys")
        }

        fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
        where
            A: de::MapAccess<'de>,
        {
            let mut values = HashMap::with_capacity(map.size_hint().unwrap_or(0));
            while let Some((id, value)) = map.next_entry::<Id, _>()? {
                if let Some(id) = id.get() {
                    values.insert(id, value);
                }
            }

            Ok(values)
        }
    }

    deserializer.deserialize_map(IdMapVisitor {
        marker: PhantomData,
    })
}

/// Deserialize the integer id keys of a map, without the values and without 0
pub fn deserialize_id_keys<'de, D, T>(deserializer: D) -> Result<Vec<T>, D::Error>
where
    D: Deserializer<'de>,
    T: From<NonZeroU32>,
{
    let entries: Vec<(Id, de::IgnoredAny)> = super::deserialize_vec_pair(deserializer)?;
    Ok(entries.into_iter().filter_map(|(id, _)| id.get()).collect())
}

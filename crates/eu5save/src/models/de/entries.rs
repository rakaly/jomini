use super::Maybe;
use arena_serde::{ArenaDeserialize, ArenaSeed};
use serde::{Deserializer, de};
use std::{fmt, marker::PhantomData};

/// Deserializes a database, `{ 0={ ... } 1=none }`, to its values. The IDs
/// and the free slots (`none`) are left out.
///
/// The slice has no spare capacity, as the values are collected outside of the
/// arena first.
pub fn deserialize_entries<'bump, 'de, D, T>(
    deserializer: D,
    allocator: &'bump arena_serde::Arena,
) -> Result<&'bump [T], D::Error>
where
    D: Deserializer<'de>,
    T: ArenaDeserialize<'bump> + 'bump,
{
    struct EntriesVisitor<'bump, T> {
        allocator: &'bump arena_serde::Arena,
        marker: PhantomData<T>,
    }

    impl<'bump, 'de, T> de::Visitor<'de> for EntriesVisitor<'bump, T>
    where
        T: ArenaDeserialize<'bump> + 'bump,
    {
        type Value = &'bump [T];

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("a map of database entries")
        }

        fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
        where
            A: de::MapAccess<'de>,
        {
            let mut values = Vec::new();
            while map.next_key::<u32>()?.is_some() {
                let value = map.next_value_seed(ArenaSeed::<Maybe<T>>::new(self.allocator))?;
                values.extend(value.into_value());
            }
            Ok(self.allocator.alloc_slice_fill_iter(values))
        }
    }

    deserializer.deserialize_map(EntriesVisitor {
        allocator,
        marker: PhantomData,
    })
}

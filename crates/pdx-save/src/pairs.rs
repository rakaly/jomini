use arena_serde::{Arena, ArenaDeserialize, ArenaSeed};
use serde::{Deserializer, de};
use std::{fmt, marker::PhantomData};

/// Collects a map, `{ a=1 b=2 }`, outside of the arena, which keeps every
/// buffer that a growing vector leaves behind. The keys and values themselves
/// are in the arena.
pub fn collect_pairs<'bump, 'de, D, K, V>(
    deserializer: D,
    allocator: &'bump Arena,
) -> Result<Vec<(K, V)>, D::Error>
where
    D: Deserializer<'de>,
    K: ArenaDeserialize<'bump> + 'bump,
    V: ArenaDeserialize<'bump> + 'bump,
{
    struct PairsVisitor<'bump, K, V> {
        allocator: &'bump Arena,
        marker: PhantomData<(K, V)>,
    }

    impl<'bump, 'de, K, V> de::Visitor<'de> for PairsVisitor<'bump, K, V>
    where
        K: ArenaDeserialize<'bump> + 'bump,
        V: ArenaDeserialize<'bump> + 'bump,
    {
        type Value = Vec<(K, V)>;

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("a map containing key value tuples")
        }

        fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
        where
            A: de::MapAccess<'de>,
        {
            let mut pairs = Vec::new();
            while let Some(pair) = map.next_entry_seed(
                ArenaSeed::new(self.allocator),
                ArenaSeed::new(self.allocator),
            )? {
                pairs.push(pair);
            }
            Ok(pairs)
        }
    }

    deserializer.deserialize_map(PairsVisitor {
        allocator,
        marker: PhantomData,
    })
}

type Pairs<'bump, K, V> = &'bump [(K, V)];

/// Deserializes a map, `{ a=1 b=2 }`, to a slice of pairs.
pub fn deserialize_pairs<'bump, 'de, D, K, V>(
    deserializer: D,
    allocator: &'bump Arena,
) -> Result<Pairs<'bump, K, V>, D::Error>
where
    D: Deserializer<'de>,
    K: ArenaDeserialize<'bump> + 'bump,
    V: ArenaDeserialize<'bump> + 'bump,
{
    let pairs = collect_pairs(deserializer, allocator)?;
    Ok(allocator.alloc_slice_fill_iter(pairs))
}

/// [`deserialize_pairs`] for a field that a save may omit.
pub fn deserialize_pairs_opt<'bump, 'de, D, K, V>(
    deserializer: D,
    allocator: &'bump Arena,
) -> Result<Option<Pairs<'bump, K, V>>, D::Error>
where
    D: Deserializer<'de>,
    K: ArenaDeserialize<'bump> + 'bump,
    V: ArenaDeserialize<'bump> + 'bump,
{
    deserialize_pairs(deserializer, allocator).map(Some)
}

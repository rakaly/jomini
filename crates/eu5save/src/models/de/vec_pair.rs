use crate::models::de::Maybe;
use arena_serde::{ArenaDeserialize, ArenaSeed};
use serde::{Deserializer, de};
use std::{fmt, marker::PhantomData};

pub fn deserialize_vec_pair_arena<'bump, 'de, D, K, V>(
    deserializer: D,
    allocator: &'bump arena_serde::Arena,
) -> Result<bumpalo::collections::Vec<'bump, (K, Option<V>)>, D::Error>
where
    D: Deserializer<'de>,
    K: ArenaDeserialize<'bump> + std::fmt::Debug + 'bump,
    V: ArenaDeserialize<'bump> + 'bump,
{
    struct VecPairArenaVisitor<'bump, K1, V1> {
        allocator: &'bump arena_serde::Arena,
        marker: PhantomData<(K1, V1)>,
    }

    impl<'bump, 'de, K1, V1> de::Visitor<'de> for VecPairArenaVisitor<'bump, K1, V1>
    where
        K1: ArenaDeserialize<'bump> + std::fmt::Debug + 'bump,
        V1: ArenaDeserialize<'bump> + 'bump,
    {
        type Value = bumpalo::collections::Vec<'bump, (K1, Option<V1>)>;

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("a map containing key value tuples")
        }

        fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
        where
            A: de::MapAccess<'de>,
        {
            let mut values = bumpalo::collections::Vec::new_in(self.allocator);

            while let Some(key) = map.next_key_seed(ArenaSeed::<K1>::new(self.allocator))? {
                let maybe_value =
                    map.next_value_seed(ArenaSeed::<Maybe<V1>>::new(self.allocator))?;
                let value = maybe_value.into_value();
                values.push((key, value));
            }

            Ok(values)
        }
    }

    deserializer.deserialize_map(VecPairArenaVisitor {
        allocator,
        marker: PhantomData,
    })
}

/// Collects a map, `{ a=1 b=2 }`, outside of the arena, which keeps every
/// buffer that a growing vector leaves behind. The keys and values themselves
/// are in the arena.
pub fn collect_pairs<'bump, 'de, D, K, V>(
    deserializer: D,
    allocator: &'bump arena_serde::Arena,
) -> Result<Vec<(K, V)>, D::Error>
where
    D: Deserializer<'de>,
    K: ArenaDeserialize<'bump> + 'bump,
    V: ArenaDeserialize<'bump> + 'bump,
{
    struct PairsVisitor<'bump, K, V> {
        allocator: &'bump arena_serde::Arena,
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
    allocator: &'bump arena_serde::Arena,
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
    allocator: &'bump arena_serde::Arena,
) -> Result<Option<Pairs<'bump, K, V>>, D::Error>
where
    D: Deserializer<'de>,
    K: ArenaDeserialize<'bump> + 'bump,
    V: ArenaDeserialize<'bump> + 'bump,
{
    deserialize_pairs(deserializer, allocator).map(Some)
}

pub fn deserialize_vec_pair_arena_required<'bump, 'de, D, K, V>(
    deserializer: D,
    allocator: &'bump arena_serde::Arena,
) -> Result<bumpalo::collections::Vec<'bump, (K, V)>, D::Error>
where
    D: Deserializer<'de>,
    K: ArenaDeserialize<'bump> + std::fmt::Debug + 'bump,
    V: ArenaDeserialize<'bump> + 'bump,
{
    struct VecPairArenaRequiredVisitor<'bump, K1, V1> {
        allocator: &'bump arena_serde::Arena,
        marker: PhantomData<(K1, V1)>,
    }

    impl<'bump, 'de, K1, V1> de::Visitor<'de> for VecPairArenaRequiredVisitor<'bump, K1, V1>
    where
        K1: ArenaDeserialize<'bump> + std::fmt::Debug + 'bump,
        V1: ArenaDeserialize<'bump> + 'bump,
    {
        type Value = bumpalo::collections::Vec<'bump, (K1, V1)>;

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("a map containing key value tuples")
        }

        fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
        where
            A: de::MapAccess<'de>,
        {
            let mut values = bumpalo::collections::Vec::new_in(self.allocator);

            while let Some(key) = map.next_key_seed(ArenaSeed::<K1>::new(self.allocator))? {
                let value = map.next_value_seed(ArenaSeed::<V1>::new(self.allocator))?;
                values.push((key, value));
            }

            Ok(values)
        }
    }

    deserializer.deserialize_map(VecPairArenaRequiredVisitor {
        allocator,
        marker: PhantomData,
    })
}

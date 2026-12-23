use super::{Maybe, collect_pairs};
use arena_serde::ArenaDeserialize;
use serde::Deserializer;

/// Deserializes a database, `{ 0={ ... } 1=none }`, to its values. The IDs
/// and the free slots (`none`) are left out.
pub fn deserialize_entries<'bump, 'de, D, T>(
    deserializer: D,
    allocator: &'bump arena_serde::Arena,
) -> Result<&'bump [T], D::Error>
where
    D: Deserializer<'de>,
    T: ArenaDeserialize<'bump> + 'bump,
{
    let entries: Vec<(u32, Maybe<T>)> = collect_pairs(deserializer, allocator)?;
    let values: Vec<T> = entries
        .into_iter()
        .filter_map(|(_, value)| value.into_value())
        .collect();
    Ok(allocator.alloc_slice_fill_iter(values))
}

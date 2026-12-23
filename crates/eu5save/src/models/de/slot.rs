use super::{Maybe, collect_pairs};
use arena_serde::ArenaDeserialize;
use serde::Deserializer;

/// A database, `{ 0={ ... } 1=none }`, whose entries can be found by ID. The
/// free slots (`none`) are left out.
///
/// The low 24 bits of an ID are its slot, and no two entries share one. The
/// high 8 bits tell the entry from earlier ones in the same slot, so an ID can
/// refer to an entry that is gone.
#[derive(Debug, PartialEq)]
pub struct SlotDatabase<'bump, Id, T> {
    /// In the order of their slots.
    entries: &'bump [(Id, T)],
}

impl<Id, T> Default for SlotDatabase<'_, Id, T> {
    fn default() -> Self {
        SlotDatabase { entries: &[] }
    }
}

impl<Id: Copy, T> SlotDatabase<'_, Id, T> {
    /// Returns an iterator over all entries in the database and their IDs
    pub fn iter(&self) -> impl Iterator<Item = (Id, &T)> {
        self.entries.iter().map(|(id, value)| (*id, value))
    }

    /// Returns an iterator over all entries in the database
    pub fn values(&self) -> impl Iterator<Item = &T> {
        self.entries.iter().map(|(_, value)| value)
    }
}

impl<Id: Copy + PartialEq, T> SlotDatabase<'_, Id, T>
where
    u32: From<Id>,
{
    pub fn get(&self, id: Id) -> Option<&T> {
        let index = self
            .entries
            .binary_search_by_key(&slot(id), |(id, _)| slot(*id))
            .ok()?;
        let (found, value) = &self.entries[index];
        (*found == id).then_some(value)
    }
}

fn slot<Id>(id: Id) -> u32
where
    u32: From<Id>,
{
    u32::from(id) & 0x00ff_ffff
}

impl<'bump, Id, T> ArenaDeserialize<'bump> for SlotDatabase<'bump, Id, T>
where
    Id: ArenaDeserialize<'bump> + Copy + 'bump,
    T: ArenaDeserialize<'bump> + 'bump,
    u32: From<Id>,
{
    fn deserialize_in_arena<'de, D>(
        deserializer: D,
        allocator: &'bump arena_serde::Arena,
    ) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        let entries: Vec<(Id, Maybe<T>)> = collect_pairs(deserializer, allocator)?;
        let mut entries: Vec<(Id, T)> = entries
            .into_iter()
            .filter_map(|(id, value)| Some((id, value.into_value()?)))
            .collect();
        // Saves are in this order already.
        entries.sort_unstable_by_key(|(id, _)| slot(*id));
        Ok(SlotDatabase {
            entries: allocator.alloc_slice_fill_iter(entries),
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::models::{BStr, TradePathId};
    use jomini::{TextDeserializer, Utf8Encoding};

    /// Slot 2 is free, slot 3 is missing, and slot 4 holds a second entry.
    #[test]
    fn find_by_id() {
        for data in [
            "0=a 1=b 2=none 16777220=e 5=f",
            "5=f 16777220=e 0=a 2=none 1=b",
        ] {
            let arena = arena_serde::Arena::new();
            let mut deserializer =
                TextDeserializer::from_slice(data.as_bytes(), Utf8Encoding::new());
            let database: SlotDatabase<TradePathId, BStr> =
                SlotDatabase::deserialize_in_arena(&mut deserializer, &arena).unwrap();
            let get = |id| database.get(TradePathId::new(id)).map(|x| x.to_str());
            for (id, value) in [(0, "a"), (1, "b"), (16777220, "e"), (5, "f")] {
                assert_eq!(get(id), Some(value), "{id}");
            }
            for id in [2, 3, 4, 6, 33554436, 16777221] {
                assert_eq!(get(id), None, "{id}");
            }
            let entries: Vec<_> = database
                .iter()
                .map(|(id, value)| (id.value(), value.to_str()))
                .collect();
            assert_eq!(entries, [(0, "a"), (1, "b"), (16777220, "e"), (5, "f")]);
            assert!(
                database
                    .values()
                    .map(|x| x.to_str())
                    .eq(["a", "b", "e", "f"])
            );
        }
    }
}

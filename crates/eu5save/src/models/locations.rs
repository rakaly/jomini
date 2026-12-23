use crate::{
    Eu5Date,
    models::{
        self, EstateKind, MarketId, PopulationType, ReligionId,
        countries::CountryId,
        countries::CountryTag,
        de::{deserialize_pairs, deserialize_pairs_opt, deserialize_vec_capacity},
    },
};
use arena_serde::{ArenaDeserialize, ArenaSeed};
use serde::{Deserialize, de};
use std::{
    fmt,
    ops::{Index, IndexMut},
};

#[derive(
    Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, Deserialize, Default, ArenaDeserialize,
)]
#[serde(transparent)]
pub struct LocationId(u32);

impl LocationId {
    #[inline]
    pub fn new(id: u32) -> Self {
        LocationId(id)
    }

    #[inline]
    pub fn value(self) -> u32 {
        self.0
    }
}

#[derive(
    Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, Deserialize, Default, ArenaDeserialize,
)]
#[serde(transparent)]
pub struct LocationIdx(u32);

impl LocationIdx {
    #[inline]
    pub fn new(idx: u32) -> Self {
        LocationIdx(idx)
    }

    #[inline]
    pub fn value(self) -> u32 {
        self.0
    }
}

#[derive(Debug, ArenaDeserialize)]
pub struct Locations<'bump> {
    #[arena(deserialize_with = "deserialize_locations_arena")]
    pub locations: LocationsDataArena<'bump>,
}

#[derive(Debug)]
pub struct LocationsDataArena<'bump> {
    ids: &'bump [LocationId],
    values: &'bump [Location<'bump>],
}

impl<'bump> Locations<'bump> {
    pub fn iter(&self) -> LocationsIter<'bump> {
        LocationsIter::new(self.locations.ids, self.locations.values)
    }

    pub fn get(&self, id: LocationId) -> Option<LocationIdx> {
        // Fast path: check if the location is at the same index as its ID (1-based)
        let index = (id.value().saturating_sub(1)) as usize;
        if self.locations.ids.get(index).is_some_and(|loc| loc == &id) {
            return Some(LocationIdx(index as u32));
        }

        self.locations
            .ids
            .iter()
            .position(|location| location == &id)
            .map(|idx| LocationIdx(idx as u32))
    }

    pub fn index(&self, idx: LocationIdx) -> LocationEntry<'bump> {
        LocationEntry {
            idx,
            ids: self.locations.ids,
            values: self.locations.values,
        }
    }

    pub fn len(&self) -> usize {
        self.locations.ids.len()
    }

    pub fn is_empty(&self) -> bool {
        self.locations.ids.is_empty()
    }

    pub fn create_index<T: Clone>(&self, initial: T) -> LocationIndexedVec<T> {
        LocationIndexedVec {
            data: vec![initial; self.len()],
        }
    }
}

#[derive(Debug, ArenaDeserialize)]
pub struct Location<'bump> {
    #[arena(default)]
    pub owner: CountryId,
    #[arena(default)]
    pub controller: CountryId,
    /// The owner before the last change of owner. The same as `owner` when no
    /// other country had the location before. The country can be gone from the
    /// save.
    pub previous_owner: Option<CountryId>,
    /// The date that `owner` took the location, or the start of the campaign.
    ///
    /// Every version records this and `previous_owner`, and unlike
    /// `ownership_history` they include the changes of civil wars and revolts.
    pub last_owner_change: Option<Eu5Date>,
    /// The countries that have a core on the location, mostly one.
    #[arena(default, deserialize_with = "deserialize_vec_capacity::<_, _, 1>")]
    pub cores: &'bump [CountryId],
    /// How far each country has integrated the location. The owner has one
    /// entry, and earlier owners can keep theirs.
    #[arena(
        default,
        alias = "integration_data",
        deserialize_with = "deserialize_vec_capacity::<_, _, 1>"
    )]
    pub integration: &'bump [LocationIntegration],
    pub religion: Option<ReligionId>,
    #[arena(default)]
    pub control: f64, // 0.0 to 1.0
    #[arena(default)]
    pub development: f64, // 0.0 to 100.0...
    #[arena(default)]
    pub population: LocationPopulation<'bump>,
    #[arena(default, alias = "max_raw_material_workers")]
    pub rgo_level: f64,
    pub market: Option<MarketId>,
    #[arena(default)]
    pub market_access: f64, // 0.0 to 1.0
    #[arena(default)]
    pub market_attraction: f64, // 0.0 to 1.0
    #[arena(default)]
    pub prosperity: f64, // 0.0 to 1.0
    #[arena(default)]
    pub proximity: f64, // 0.0 to 100.0
    #[arena(default)]
    pub local_proximity_propagation: f64,
    /// The tax base: what can be taxed each month after control, in ducats.
    #[arena(default)]
    pub tax: f64,
    /// `tax` by estate. Empty where control is 0.
    #[arena(default, deserialize_with = "deserialize_pairs")]
    pub estate_tax: &'bump [(EstateKind, f64)],
    /// The wealth: what could be taxed each month at full control, in ducats.
    #[arena(default)]
    pub possible_tax: f64,
    /// `possible_tax` by estate. `None` when the save omits it, as 1.0 does for
    /// every location and later versions do where there is no wealth.
    #[arena(default, deserialize_with = "deserialize_pairs_opt")]
    pub estate_possible_tax: Option<&'bump [(EstateKind, f64)]>,
    pub raw_material: Option<models::GoodName<'bump>>,
    #[arena(default)]
    pub rank: LocationRank,
    /// The owners that the location has had since 1.4, in date order. The
    /// `owner` field above is the current owner, and this is the historical
    /// source for a map at a past date. Most changes made by a civil war or a
    /// revolt are missing.
    #[arena(default)]
    pub ownership_history: &'bump [LocationOwnership<'bump>],
    /// Key of the location's province in [`models::Gamestate::provinces`].
    pub province: Option<u32>,
}

/// One entry of [`Location::integration`].
#[derive(Debug, Clone, Copy, PartialEq, ArenaDeserialize)]
pub struct LocationIntegration {
    #[arena(default, alias = "integration_owner")]
    pub country: CountryId,
    #[arena(alias = "integration")]
    pub state: IntegrationState,
    /// 0.0 to 100.0. The way out of [`IntegrationState::Conquered`]. It means
    /// nothing in the other states. The game omits a progress of 0, so a
    /// conquered location without one is at 0, such as one just taken.
    #[arena(alias = "integration_progress")]
    pub progress: Option<f64>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, ArenaDeserialize)]
#[arena(rename_all = "snake_case")]
pub enum IntegrationState {
    Conquered,
    Integrated,
    Core,
    Colonized,
    None,
    #[arena(other)]
    Other,
}

/// One entry of a [`Location::ownership_history`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, ArenaDeserialize)]
pub struct LocationOwnership<'bump> {
    /// The date the country took the location, if recorded in the save.
    pub date: Option<Eu5Date>,
    /// The country that took the location. An entry that makes the location
    /// unowned has no owner in the save and gets the dummy country, in the
    /// same way as [`Location::owner`]. Such an entry has the tag `---`.
    #[arena(default)]
    pub owner: CountryId,
    /// The tag of the owner at that date. A country can change its tag later,
    /// so this is not always the current tag of `owner`.
    pub tag: CountryTag<'bump>,
}

#[derive(Debug, ArenaDeserialize, PartialEq, Eq, Default)]
#[arena(rename_all = "snake_case")]
pub enum LocationRank {
    RuralSettlement,
    Town,
    City,
    Megalopolis,
    #[default]
    #[arena(other)]
    Other,
}

#[derive(Debug, Default, ArenaDeserialize)]
pub struct LocationPopulation<'bump> {
    #[arena(default)]
    pub pops: &'bump [models::PopId],
    /// What the last population tick changed. The game shows these as
    /// "Last month change".
    #[arena(default)]
    pub changes: PopulationChanges<'bump>,
    /// `None` when the save omits the statistics.
    pub pop_stats: Option<PopStats<'bump>>,
}

/// Statistics by pop type.
#[derive(Debug, Default)]
pub struct PopStats<'bump> {
    /// The employment of the pop types that work raw materials or make
    /// subsistence goods. Tribesmen are left out: they do neither.
    pub peasants: PopTypeStats,
    pub laborers: PopTypeStats,
    pub slaves: PopTypeStats,
    /// What the last month changed, for all pop types and causes. This is the
    /// complete record: [`LocationPopulation::changes`] leaves out promotions
    /// and demotions that cancel.
    ///
    /// Moves from one pop type to another are two changes, and so are most
    /// conversions and assimilations, so they add up to about 0.
    pub changes: &'bump [PopTypeChange],
}

/// Amounts of one pop type, in the unit of [`models::Population::size`].
#[derive(Debug, Default)]
pub struct PopTypeStats {
    /// Working the location's raw material.
    pub employed_in_rgo: f64,
    /// Without work. Unemployed peasants make subsistence (`Base`) goods.
    pub unemployed: f64,
}

/// The change of one pop type from one cause in the last month.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct PopTypeChange {
    pub kind: PopulationType,
    pub cause: PopulationChangeCause,
    /// Below 0 for a loss, in the unit of [`models::Population::size`].
    pub change: f64,
}

/// Why the number of people changed.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Deserialize)]
pub enum PopulationChangeCause {
    /// Births less deaths, so it can be below 0.
    Reproduction,
    MigrationIn,
    MigrationOut,
    MigrationOutDiscrimination,
    PromotionIn,
    PromotionOut,
    DemotionIn,
    DemotionOut,
    Assimilation,
    AssimilationCabinet,
    Conversion,
    ConversionBuilding,
    ConversionCabinet,
    Starvation,
    Military,
    Disease,
    LeviesIn,
    LeviesOut,
    Mercenaries,
    SlaveTrade,
    InternalSlaveTrade,
    Enslaved,
    LiberatedSlaves,
    BuildingIn,
    Movement,
    AntiMovement,
    Events,
    #[serde(other)]
    Other,
}

impl<'bump> ArenaDeserialize<'bump> for PopStats<'bump> {
    fn deserialize_in_arena<'de, D>(
        deserializer: D,
        allocator: &'bump arena_serde::Arena,
    ) -> Result<Self, D::Error>
    where
        D: de::Deserializer<'de>,
    {
        struct PopStatsVisitor<'bump>(&'bump arena_serde::Arena);

        impl<'de, 'bump> de::Visitor<'de> for PopStatsVisitor<'bump> {
            type Value = PopStats<'bump>;

            fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
                formatter.write_str("a map of pop types to statistics")
            }

            fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
            where
                A: de::MapAccess<'de>,
            {
                let mut result = PopStats::default();
                let mut changes = Vec::new();
                while let Some(kind) = map.next_key()? {
                    let stats = map.next_value_seed(PopTypeStatsSeed {
                        kind,
                        changes: &mut changes,
                    })?;
                    match kind {
                        PopulationType::Peasants => result.peasants = stats,
                        PopulationType::Laborers => result.laborers = stats,
                        PopulationType::Slaves => result.slaves = stats,
                        _ => {}
                    }
                }
                result.changes = self.0.alloc_slice_copy(&changes);
                Ok(result)
            }
        }

        deserializer.deserialize_map(PopStatsVisitor(allocator))
    }
}

/// Reads the statistics of one pop type, and adds its changes to those of the
/// location.
struct PopTypeStatsSeed<'a> {
    kind: PopulationType,
    changes: &'a mut Vec<PopTypeChange>,
}

impl<'de> de::DeserializeSeed<'de> for PopTypeStatsSeed<'_> {
    type Value = PopTypeStats;

    fn deserialize<D>(self, deserializer: D) -> Result<Self::Value, D::Error>
    where
        D: de::Deserializer<'de>,
    {
        deserializer.deserialize_map(self)
    }
}

impl<'de> de::Visitor<'de> for PopTypeStatsSeed<'_> {
    type Value = PopTypeStats;

    fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
        formatter.write_str("the statistics of a pop type")
    }

    fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
    where
        A: de::MapAccess<'de>,
    {
        #[derive(Deserialize)]
        #[serde(field_identifier, rename_all = "snake_case")]
        enum Field {
            EmployedInRgo,
            Unemployed,
            Changes,
            #[serde(other)]
            Other,
        }

        let mut stats = PopTypeStats::default();
        while let Some(field) = map.next_key()? {
            match field {
                Field::EmployedInRgo => stats.employed_in_rgo = map.next_value()?,
                Field::Unemployed => stats.unemployed = map.next_value()?,
                Field::Changes => map.next_value_seed(PopTypeChangesSeed {
                    kind: self.kind,
                    changes: self.changes,
                })?,
                Field::Other => {
                    map.next_value::<de::IgnoredAny>()?;
                }
            }
        }
        Ok(stats)
    }
}

/// Reads causes and their changes, `{ Reproduction=0.00575 ... }`.
struct PopTypeChangesSeed<'a> {
    kind: PopulationType,
    changes: &'a mut Vec<PopTypeChange>,
}

impl<'de> de::DeserializeSeed<'de> for PopTypeChangesSeed<'_> {
    type Value = ();

    fn deserialize<D>(self, deserializer: D) -> Result<Self::Value, D::Error>
    where
        D: de::Deserializer<'de>,
    {
        deserializer.deserialize_map(self)
    }
}

impl<'de> de::Visitor<'de> for PopTypeChangesSeed<'_> {
    type Value = ();

    fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
        formatter.write_str("a map of causes to changes")
    }

    fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
    where
        A: de::MapAccess<'de>,
    {
        while let Some(cause) = map.next_key()? {
            self.changes.push(PopTypeChange {
                kind: self.kind,
                cause,
                change: map.next_value()?,
            });
        }
        Ok(())
    }
}

/// The population changes of the last tick, grouped by cause. The save keeps
/// the changes of only the last tick, so this is a record of what happened,
/// not a prediction of the next tick.
#[derive(Debug, Default, ArenaDeserialize)]
pub struct PopulationChanges<'bump> {
    /// People who were born.
    #[arena(default, alias = "Reproduction")]
    pub reproduction: PopulationChange<'bump>,
}

/// One cause of population change, with one entry for each country that had
/// people it changed.
#[derive(Debug, Default, ArenaDeserialize)]
pub struct PopulationChange<'bump> {
    #[arena(default)]
    pub data: &'bump [PopulationChangeEntry],
}

impl PopulationChange<'_> {
    /// The sum of the change over all countries, in the same unit as
    /// [`models::Population::size`].
    pub fn total(&self) -> f64 {
        self.data.iter().map(|entry| entry.change).sum()
    }
}

/// The change of the people of one country in a location.
#[derive(Debug, Clone, Copy, PartialEq, ArenaDeserialize)]
pub struct PopulationChangeEntry {
    /// The country that the people belong to. This is the owner of the building
    /// that they work in, or else their own owner, or else the owner of the
    /// location. The dummy country on land without an owner.
    #[arena(default)]
    pub owner: CountryId,
    /// The change in size, in the same unit as [`models::Population::size`].
    #[arena(default)]
    pub change: f64,
}

#[inline]
fn deserialize_locations_arena<'de, 'bump, D>(
    deserializer: D,
    allocator: &'bump arena_serde::Arena,
) -> Result<LocationsDataArena<'bump>, D::Error>
where
    D: serde::Deserializer<'de>,
{
    struct LocationsVisitor<'bump>(&'bump arena_serde::Arena);

    impl<'de, 'bump> de::Visitor<'de> for LocationsVisitor<'bump> {
        type Value = LocationsDataArena<'bump>;

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("a map containing location entries")
        }

        fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
        where
            A: de::MapAccess<'de>,
        {
            // There's approximately 30,000 locations in game.
            let mut location_ids = bumpalo::collections::Vec::with_capacity_in(30000, self.0);
            let mut location_values = bumpalo::collections::Vec::with_capacity_in(30000, self.0);
            while let Some((key, value)) =
                map.next_entry_seed(ArenaSeed::new(self.0), ArenaSeed::new(self.0))?
            {
                location_ids.push(key);
                location_values.push(value);
            }

            Ok(LocationsDataArena {
                ids: location_ids.into_bump_slice(),
                values: location_values.into_bump_slice(),
            })
        }
    }

    deserializer.deserialize_map(LocationsVisitor(allocator))
}

#[derive(Debug, Clone)]
pub struct LocationsIter<'bump> {
    index: LocationIdx,
    ids: &'bump [LocationId],
    values: &'bump [Location<'bump>],
}

impl<'bump> LocationsIter<'bump> {
    pub fn new(ids: &'bump [LocationId], values: &'bump [Location<'bump>]) -> Self {
        LocationsIter {
            index: LocationIdx(0),
            ids,
            values,
        }
    }
}

impl<'bump> Iterator for LocationsIter<'bump> {
    type Item = LocationEntry<'bump>;

    fn next(&mut self) -> Option<Self::Item> {
        if (self.index.0 as usize) < self.ids.len() {
            let result = LocationEntry {
                idx: self.index,
                ids: self.ids,
                values: self.values,
            };
            self.index.0 += 1;
            Some(result)
        } else {
            None
        }
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        let len = self.ids.len() - (self.index.0 as usize);
        (len, Some(len))
    }
}

#[derive(Debug)]
pub struct LocationEntry<'bump> {
    idx: LocationIdx,
    ids: &'bump [LocationId],
    values: &'bump [Location<'bump>],
}

impl<'bump> LocationEntry<'bump> {
    #[inline]
    pub fn idx(&self) -> LocationIdx {
        self.idx
    }

    #[inline]
    pub fn id(&self) -> LocationId {
        self.ids[self.idx.0 as usize]
    }

    #[inline]
    pub fn location(&self) -> &'bump Location<'bump> {
        &self.values[self.idx.0 as usize]
    }
}

#[derive(Debug, Clone)]
pub struct LocationIndexedVec<T> {
    data: Vec<T>,
}

impl<T> LocationIndexedVec<T> {
    /// A vector with `len` copies of `value`. Prefer
    /// [`Locations::create_index`] when the locations are at hand; this
    /// constructor serves tests and callers that only know the count.
    pub fn filled(len: usize, value: T) -> Self
    where
        T: Clone,
    {
        Self {
            data: vec![value; len],
        }
    }

    pub fn iter(&self) -> std::slice::Iter<'_, T> {
        self.data.iter()
    }

    pub fn len(&self) -> usize {
        self.data.len()
    }

    pub fn is_empty(&self) -> bool {
        self.data.is_empty()
    }
}

impl<T> IndexMut<LocationIdx> for LocationIndexedVec<T> {
    #[inline]
    fn index_mut(&mut self, index: LocationIdx) -> &mut Self::Output {
        &mut self.data[index.0 as usize]
    }
}

impl<T> Index<LocationIdx> for LocationIndexedVec<T> {
    type Output = T;

    #[inline]
    fn index(&self, index: LocationIdx) -> &Self::Output {
        &self.data[index.0 as usize]
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use jomini::{TextDeserializer, Utf8Encoding, text::de::TextTapeDeserializer};

    /// Location 134 in a 1346 save: Denmark held it from the start of the
    /// campaign, and Skane took it on 1338.6.3.
    #[test]
    fn ownership_history() {
        #[derive(ArenaDeserialize)]
        struct Wrapper<'bump> {
            location: Location<'bump>,
        }

        let data = r#"location={
            owner=5
            ownership_history={ {
                    date=1337.4.1
                    owner=4
                    tag="DAN"
                } {
                    date=1338.6.3
                    owner=5
                    tag="SKE"
                } }
        }"#;

        let allocator = arena_serde::Arena::new();
        let deserializer =
            TextTapeDeserializer::from_utf8_slice(data.as_bytes()).expect("valid text data");
        let location = Wrapper::deserialize_in_arena(&deserializer, &allocator)
            .expect("location deserializes")
            .location;

        let [first, second] = location.ownership_history else {
            panic!("expected two ownership entries")
        };
        assert_eq!(first.date, Eu5Date::from_ymd_opt(1337, 4, 1));
        assert_eq!(first.owner, CountryId::new(4));
        assert_eq!(first.tag.as_str(), "DAN");
        assert_eq!(second.date, Eu5Date::from_ymd_opt(1338, 6, 3));
        assert_eq!(second.owner, CountryId::new(5));
        assert_eq!(second.tag.as_str(), "SKE");

        // The last entry at or before the save date is the current owner.
        assert_eq!(second.owner, location.owner);
    }

    /// A location can have an undated owner and later become unowned.
    #[test]
    fn ownership_history_with_missing_fields() {
        #[derive(ArenaDeserialize)]
        struct Wrapper<'bump> {
            location: Location<'bump>,
        }

        let data = r#"location={
            ownership_history={ {
                    owner=606
                    tag="KOR"
                } {
                    date=1352.3.1
                    tag="---"
                } }
        }"#;

        let allocator = arena_serde::Arena::new();
        let deserializer =
            TextTapeDeserializer::from_utf8_slice(data.as_bytes()).expect("valid text data");
        let location = Wrapper::deserialize_in_arena(&deserializer, &allocator)
            .expect("location to deserialize")
            .location;

        let history = location.ownership_history;
        assert_eq!(history.len(), 2);
        assert_eq!(history[0].date, None);
        assert_eq!(history[0].owner, CountryId::new(606));
        assert_eq!(history[0].tag.as_str(), "KOR");
        assert!(history[1].owner.is_dummy());
        assert_eq!(history[1].date, Eu5Date::from_ymd_opt(1352, 3, 1));
    }

    #[test]
    fn population_changes() {
        #[derive(ArenaDeserialize)]
        struct Wrapper<'bump> {
            location: Location<'bump>,
        }

        let data = r#"location={
            population={
                changes={
                    MigrationIn={
                        data={ {
                                owner=4
                                change=0.044
                            } }
                    }
                    Reproduction={
                        data={ {
                                owner=3
                                change=0.00507
                            } {
                                owner=5
                                change=0.001
                            } }
                    }
                }
                pops={ 3 4 5 }
            }
        }"#;

        let allocator = arena_serde::Arena::new();
        let deserializer =
            TextTapeDeserializer::from_utf8_slice(data.as_bytes()).expect("valid text data");
        let location = Wrapper::deserialize_in_arena(&deserializer, &allocator)
            .expect("location deserializes")
            .location;

        let reproduction = &location.population.changes.reproduction;
        assert_eq!(reproduction.data.len(), 2);
        assert_eq!(reproduction.data[0].owner, CountryId::new(3));
        assert_eq!(reproduction.data[0].change, 0.00507);
        assert!((reproduction.total() - 0.00607).abs() < 1e-9);
    }

    /// The keys of `changes` are strings in binary saves, so a melted save
    /// has them quoted.
    #[test]
    fn population_changes_from_melted_save() {
        #[derive(ArenaDeserialize)]
        struct Wrapper<'bump> {
            location: Location<'bump>,
        }

        let data = r#"location={
            population={
                changes={
                    "Reproduction"={
                        data={ {
                                owner=906033435
                                change=0.01106
                            } }
                    }
                }
            }
        }"#;

        let allocator = arena_serde::Arena::new();
        let deserializer =
            TextTapeDeserializer::from_utf8_slice(data.as_bytes()).expect("valid text data");
        let location = Wrapper::deserialize_in_arena(&deserializer, &allocator)
            .expect("location deserializes")
            .location;

        assert_eq!(location.population.changes.reproduction.total(), 0.01106);
    }

    #[test]
    fn population_changes_are_optional() {
        #[derive(ArenaDeserialize)]
        struct Wrapper<'bump> {
            location: Location<'bump>,
        }

        let allocator = arena_serde::Arena::new();
        let deserializer =
            TextTapeDeserializer::from_utf8_slice(b"location={ population={ pops={ 3 } } }")
                .expect("valid text data");
        let location = Wrapper::deserialize_in_arena(&deserializer, &allocator)
            .expect("location deserializes")
            .location;

        assert!(location.population.changes.reproduction.data.is_empty());
        assert_eq!(location.population.changes.reproduction.total(), 0.0);
    }

    /// A location of a 1.4 save, shortened to two pop types.
    #[test]
    fn pop_type_changes() {
        #[derive(ArenaDeserialize)]
        struct Wrapper<'bump> {
            location: Location<'bump>,
        }

        let data = r#"location={
            population={
                pop_stats={
                    laborers={
                        last=0.00948
                        unemployed=0.20223
                        employed_in_rgo=6
                        changes={ Reproduction=0.00168 PromotionIn=0.0078 }
                    }
                    tribesmen={ changes={ "MigrationOut"=-0.001 NewCause=0.5 } }
                    soldiers={ changes={ } }
                }
            }
        }"#;
        let allocator = arena_serde::Arena::new();
        let mut deserializer = TextDeserializer::from_slice(data.as_bytes(), Utf8Encoding::new());
        let location = Wrapper::deserialize_in_arena(&mut deserializer, &allocator)
            .expect("location deserializes")
            .location;

        let stats = location.population.pop_stats.expect("statistics");
        assert_eq!(stats.laborers.employed_in_rgo, 6.0);
        assert_eq!(stats.laborers.unemployed, 0.20223);
        let changes: Vec<_> = stats
            .changes
            .iter()
            .map(|x| (x.kind, x.cause, x.change))
            .collect();
        use PopulationChangeCause::*;
        assert_eq!(
            changes,
            [
                (PopulationType::Laborers, Reproduction, 0.00168),
                (PopulationType::Laborers, PromotionIn, 0.0078),
                (PopulationType::Tribesmen, MigrationOut, -0.001),
                (PopulationType::Tribesmen, Other, 0.5),
            ]
        );
    }

    #[test]
    fn ownership_history_is_optional() {
        #[derive(ArenaDeserialize)]
        struct Wrapper<'bump> {
            location: Location<'bump>,
        }

        let allocator = arena_serde::Arena::new();
        let deserializer = TextTapeDeserializer::from_utf8_slice(b"location={ owner=3 }")
            .expect("valid text data");
        let location = Wrapper::deserialize_in_arena(&deserializer, &allocator)
            .expect("location deserializes")
            .location;
        assert!(location.ownership_history.is_empty());
    }
}

use crate::models::de::Maybe;
use crate::models::{BStr, CountryId, LocationId, PopId, UnitId};
use arena_serde::{ArenaDeserialize, ArenaSeed};
use serde::{Deserialize, de};
use std::fmt;

#[derive(Debug, PartialEq, ArenaDeserialize)]
pub struct SubUnitManager<'bump> {
    #[arena(deserialize_with = "deserialize_units")]
    pub database: SubUnitDatabase<'bump>,
}

impl<'bump> SubUnitManager<'bump> {}

#[derive(Debug, PartialEq)]
pub struct SubUnitDatabase<'bump> {
    ids: &'bump [SubUnitId],
    values: &'bump [Option<SubUnit<'bump>>],
}

impl<'bump> SubUnitDatabase<'bump> {
    /// Returns an iterator over all units in the database
    pub fn iter(&self) -> impl Iterator<Item = &SubUnit<'bump>> {
        self.values.iter().filter_map(|x| x.as_ref())
    }
}

#[derive(
    Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, Deserialize, Default, ArenaDeserialize,
)]
#[serde(transparent)]
pub struct SubUnitId(u32);

impl SubUnitId {
    #[inline]
    pub fn new(id: u32) -> Self {
        SubUnitId(id)
    }

    #[inline]
    pub fn value(self) -> u32 {
        self.0
    }
}

#[derive(Debug, PartialEq)]
pub struct SubUnit<'bump> {
    pub owner: CountryId,
    pub controller: CountryId,
    pub home: LocationId,
    pub unit: UnitId,
    pub morale: f64,
    pub experience: f64,
    /// Thousands of men for a regiment, and the share of a whole ship for a
    /// ship. The game omits a strength of 1, so a missing one is 1. It does
    /// write 0. The key was `unused_strength` until 1.3.
    pub strength: f64,
    pub max_strength: f64,
    /// The pops that a levy draws from. Empty for a regular.
    pub levies: &'bump [PopId],
    /// The unit type, such as `a_footmen` or `n_cog`.
    pub unit_type: Option<BStr<'bump>>,
    pub mercenary: Option<MercenaryId>,
}

impl<'bump> ArenaDeserialize<'bump> for SubUnit<'bump> {
    fn deserialize_in_arena<'de, D>(
        deserializer: D,
        allocator: &'bump arena_serde::Arena,
    ) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        #[derive(ArenaDeserialize)]
        struct SubUnitRaw<'bump> {
            #[arena(default)]
            owner: CountryId,
            #[arena(default)]
            controller: CountryId,
            home: LocationId,
            unit: UnitId,
            // Some populated subunit records omit morale.
            #[arena(default)]
            morale: f64,
            #[arena(default)]
            experience: f64,
            #[arena(alias = "unused_strength")]
            strength: Option<f64>,
            #[arena(default)]
            max_strength: f64,
            #[arena(default)]
            levies: &'bump [PopId],
            #[arena(alias = "type")]
            unit_type: Option<BStr<'bump>>,
            mercenary: Option<MercenaryId>,
        }

        let raw = SubUnitRaw::deserialize_in_arena(deserializer, allocator)?;
        Ok(SubUnit {
            owner: raw.owner,
            controller: raw.controller,
            home: raw.home,
            unit: raw.unit,
            morale: raw.morale,
            experience: raw.experience,
            strength: raw.strength.unwrap_or(1.0),
            max_strength: raw.max_strength,
            levies: raw.levies,
            unit_type: raw.unit_type,
            mercenary: raw.mercenary,
        })
    }
}

#[derive(
    Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, Deserialize, Default, ArenaDeserialize,
)]
#[serde(transparent)]
pub struct MercenaryId(u32);

impl MercenaryId {
    #[inline]
    pub fn new(id: u32) -> Self {
        MercenaryId(id)
    }

    #[inline]
    pub fn value(self) -> u32 {
        self.0
    }
}

#[inline]
fn deserialize_units<'de, 'bump, D>(
    deserializer: D,
    allocator: &'bump arena_serde::Arena,
) -> Result<SubUnitDatabase<'bump>, D::Error>
where
    D: serde::Deserializer<'de>,
{
    struct SubUnitVisitor<'bump>(&'bump arena_serde::Arena);

    impl<'de, 'bump> de::Visitor<'de> for SubUnitVisitor<'bump> {
        type Value = SubUnitDatabase<'bump>;

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("a map containing sub-unit entries")
        }

        fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
        where
            A: de::MapAccess<'de>,
        {
            let mut unit_ids = bumpalo::collections::Vec::with_capacity_in(4096, self.0);
            let mut unit_values = bumpalo::collections::Vec::with_capacity_in(4096, self.0);
            while let Some((key, value)) = map.next_entry_seed(
                ArenaSeed::new(self.0),
                ArenaSeed::<Maybe<SubUnit<'bump>>>::new(self.0),
            )? {
                unit_ids.push(key);
                unit_values.push(value.into_value());
            }

            let ids = unit_ids.into_bump_slice();
            let values = unit_values.into_bump_slice();
            Ok(SubUnitDatabase { ids, values })
        }
    }

    deserializer.deserialize_map(SubUnitVisitor(allocator))
}

#[cfg(test)]
mod tests {
    use super::*;
    use jomini::{TextDeserializer, Utf8Encoding};

    fn deserialize<'bump>(
        data: &str,
        allocator: &'bump arena_serde::Arena,
    ) -> Result<SubUnitManager<'bump>, jomini::Error> {
        let mut deserializer = TextDeserializer::from_slice(data.as_bytes(), Utf8Encoding::new());
        SubUnitManager::deserialize_in_arena(&mut deserializer, allocator)
    }

    #[test]
    fn subunit_with_omitted_morale() {
        let allocator = arena_serde::Arena::new();
        let manager = deserialize(
            "database={ 1={ owner=767 controller=767 home=10254 unit=620757308 strength=0.098 } }",
            &allocator,
        )
        .unwrap();
        let unit = manager.database.iter().next().unwrap();
        assert_eq!(unit.morale, 0.0);
        assert_eq!(unit.strength, 0.098);
        assert_eq!(unit.home.value(), 10254);
        assert_eq!(unit.unit.value(), 620757308);
    }

    #[test]
    fn subunit_with_explicit_morale() {
        let allocator = arena_serde::Arena::new();
        let manager = deserialize(
            "database={ 1={ home=1 unit=2 morale=3.55509 } 2={ home=3 unit=4 morale=0 } 3=none }",
            &allocator,
        )
        .unwrap();
        let values: Vec<_> = manager.database.iter().map(|unit| unit.morale).collect();
        assert_eq!(values, [3.55509, 0.0]);
    }

    #[test]
    fn subunit_kinds() {
        let allocator = arena_serde::Arena::new();
        let manager = deserialize(
            "database={
                1={ owner=7 controller=7 home=1 unit=2 type=a_footmen }
                2={ owner=7 controller=7 home=1 unit=2 type=n_fishing_boat levies={ 10 11 } }
                3={ owner=2 controller=7 home=1 unit=2 type=a_pikemen mercenary=50331682 }
                4={ home=1 unit=2 }
                5={ home=1 unit=2 strength=0 }
                6={ home=1 unit=2 unused_strength=0.8 }
            }",
            &allocator,
        )
        .unwrap();
        let units: Vec<_> = manager.database.iter().collect();
        assert_eq!(units[0].unit_type.unwrap().to_str(), "a_footmen");
        assert!(units[0].levies.is_empty());
        assert_eq!(units[0].mercenary, None);
        assert_eq!(units[1].unit_type.unwrap().to_str(), "n_fishing_boat");
        assert_eq!(units[1].levies.len(), 2);
        assert_eq!(units[2].mercenary, Some(MercenaryId::new(50331682)));
        assert_eq!(units[2].owner, CountryId::new(2));
        assert_eq!(units[2].controller, CountryId::new(7));
        assert_eq!(units[3].unit_type, None);
        let strengths: Vec<_> = units[3..].iter().map(|unit| unit.strength).collect();
        assert_eq!(strengths, [1.0, 0.0, 0.8]);
    }

    #[test]
    fn invalid_morale_remains_an_error() {
        let allocator = arena_serde::Arena::new();
        assert!(
            deserialize(
                "database={ 1={ home=1 unit=2 morale=invalid } }",
                &allocator
            )
            .is_err()
        );
    }

    #[test]
    fn missing_home_remains_an_error() {
        let allocator = arena_serde::Arena::new();
        let error = deserialize("database={ 1={ unit=2 morale=1 } }", &allocator).unwrap_err();
        assert!(error.to_string().contains("home"));
    }

    #[test]
    fn missing_parent_unit_remains_an_error() {
        let allocator = arena_serde::Arena::new();
        let error = deserialize("database={ 1={ home=1 morale=1 } }", &allocator).unwrap_err();
        assert!(error.to_string().contains("unit"));
    }
}

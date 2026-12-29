use super::ProvinceId;
use crate::{de::deserialize_ids, CountryTag, Hoi4Date};
use jomini::JominiDeserialize;
use serde::{de, Deserializer, Serialize};
use std::fmt;

#[derive(JominiDeserialize, Debug, Default, Clone, Serialize)]
pub struct Diplomacy {
    #[jomini(
        default,
        alias = "active_relations",
        deserialize_with = "deserialize_relations"
    )]
    pub relations: Relations,

    /// The day on which the country surrendered. It stays when the country is
    /// liberated.
    pub capitulated_date: Option<Hoi4Date>,

    pub faction_join_date: Option<Hoi4Date>,

    /// How independent the country is from its overlord. `None` when it
    /// has no overlord.
    pub autonomy_state: Option<AutonomyState>,
}

#[derive(JominiDeserialize, Debug, Clone, Serialize)]
pub struct AutonomyState {
    /// The level (eg: autonomy_dominion)
    pub current_state: String,
}

/// The wars and subjects of a country. The save writes each one only once: a war
/// under its `first` country, and a subject under its overlord. To find all wars
/// of a country, search all countries.
#[derive(Debug, Default, Clone, Serialize)]
pub struct Relations {
    /// The wars that are still fought. When a war ends, the game deletes it with
    /// its casualties.
    pub wars: Vec<War>,
    pub subjects: Vec<Subject>,
}

/// A war between two countries. The save has no larger wars, so a world war is
/// many of these.
#[derive(JominiDeserialize, Debug, Clone, Serialize)]
pub struct War {
    pub first: CountryTag,
    pub second: CountryTag,
    pub start_date: Hoi4Date,

    /// The men that `first` lost
    #[jomini(default)]
    pub first_casualties: u32,

    /// The men that `second` lost
    #[jomini(default)]
    pub second_casualties: u32,

    #[jomini(default, alias = "war_score_first_vs_second")]
    pub first_score: WarScore,
    #[jomini(default, alias = "war_score_second_vs_first")]
    pub second_score: WarScore,
}

#[derive(JominiDeserialize, Debug, Default, Clone, Serialize)]
pub struct WarScore {
    /// The provinces that the country took from the control of the other one.
    /// The list also holds the country's own provinces that it retook,
    /// provinces that a third country owns, and provinces that it lost again.
    #[jomini(default, deserialize_with = "deserialize_ids")]
    pub captured_provinces: Vec<ProvinceId>,
}

#[derive(JominiDeserialize, Debug, Clone, Serialize)]
pub struct Subject {
    #[jomini(alias = "first")]
    pub overlord: CountryTag,
    #[jomini(alias = "second")]
    pub subject: CountryTag,
}

/// Keeps only the wars and subjects. A country has a relation with most other
/// countries, and most relations are neither.
fn deserialize_relations<'de, D>(deserializer: D) -> Result<Relations, D::Error>
where
    D: Deserializer<'de>,
{
    #[derive(JominiDeserialize)]
    struct Relation {
        war_relation: Option<War>,
        puppet: Option<Subject>,
    }

    struct RelationsVisitor;

    impl<'de> de::Visitor<'de> for RelationsVisitor {
        type Value = Relations;

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("a map of country tags to relations")
        }

        fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
        where
            A: de::MapAccess<'de>,
        {
            let mut relations = Relations::default();
            while let Some((_, relation)) = map.next_entry::<de::IgnoredAny, Relation>()? {
                relations.wars.extend(relation.war_relation);
                relations.subjects.extend(relation.puppet);
            }
            Ok(relations)
        }
    }

    deserializer.deserialize_map(RelationsVisitor)
}

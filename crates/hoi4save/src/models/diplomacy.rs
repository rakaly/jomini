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

    /// What the country is to its overlord. `None` for one without.
    pub autonomy_state: Option<AutonomyState>,
}

#[derive(JominiDeserialize, Debug, Clone, Serialize)]
pub struct AutonomyState {
    /// The level (eg: autonomy_dominion)
    pub current_state: String,
}

/// The save writes each relation once, in the country that is its `first`.
#[derive(Debug, Default, Clone, Serialize)]
pub struct Relations {
    /// The game deletes a war, with its casualties, when the war ends
    pub wars: Vec<War>,
    pub subjects: Vec<Subject>,
}

/// Two countries at war with each other. The save has no war with sides and a
/// name.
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
    pub start_date: Hoi4Date,
}

/// A country has a relation with most other countries. Only few are a war or
/// a subject.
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

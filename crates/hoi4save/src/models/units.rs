use crate::CountryTag;
use jomini::JominiDeserialize;
use serde::{de, Deserialize, Deserializer, Serialize};
use std::fmt;

#[derive(JominiDeserialize, Debug, Default, Clone, Serialize)]
pub struct Units {
    #[jomini(default, alias = "division", duplicated)]
    pub divisions: Vec<Division>,
    #[jomini(default, alias = "fleet", duplicated)]
    pub fleets: Vec<Fleet>,
}

impl Units {
    pub fn ships(&self) -> impl Iterator<Item = &Ship> {
        self.fleets
            .iter()
            .flat_map(|x| &x.task_forces)
            .flat_map(|x| &x.ships)
    }
}

#[derive(JominiDeserialize, Debug, Clone, Serialize)]
pub struct Division {
    #[jomini(default)]
    pub army_manpower: ArmyManpower,
}

/// The number of men in a division, all nationalities together
#[derive(JominiDeserialize, Debug, Default, Clone, Serialize)]
pub struct ArmyManpower {
    /// The men in the division now
    #[jomini(
        default,
        alias = "army_manpower_value",
        deserialize_with = "deserialize_men"
    )]
    pub value: u32,

    /// The men in the division at full strength
    #[jomini(
        default,
        alias = "army_manpower_need",
        deserialize_with = "deserialize_men"
    )]
    pub need: u32,
}

/// Adds up `{ value={ tag="GER" value=100 } value={ tag="ITA" value=20 } }`
fn deserialize_men<'de, D>(deserializer: D) -> Result<u32, D::Error>
where
    D: Deserializer<'de>,
{
    #[derive(JominiDeserialize)]
    struct Men {
        #[jomini(alias = "value", duplicated)]
        nationalities: Vec<Nationality>,
    }

    #[derive(JominiDeserialize)]
    struct Nationality {
        #[jomini(default)]
        value: u32,
    }

    let men = Men::deserialize(deserializer)?;
    Ok(men.nationalities.iter().map(|x| x.value).sum())
}

#[derive(JominiDeserialize, Debug, Clone, Serialize)]
pub struct Fleet {
    #[jomini(default, alias = "task_force", duplicated)]
    pub task_forces: Vec<TaskForce>,
}

#[derive(JominiDeserialize, Debug, Clone, Serialize)]
pub struct TaskForce {
    #[jomini(default, alias = "ship", duplicated)]
    pub ships: Vec<Ship>,
}

#[derive(JominiDeserialize, Debug, Clone, Serialize)]
pub struct Ship {
    /// The role of the ship (eg: heavy_cruiser)
    pub definition: String,
}

#[derive(JominiDeserialize, Debug, Clone, Serialize)]
pub struct AirWing {
    /// The country that owns the wing
    pub tag: CountryTag,

    /// The number of planes
    #[jomini(default)]
    pub count: u32,
}

/// Collects the wings from the pools of all countries
pub(super) fn deserialize_air_wings<'de, D>(deserializer: D) -> Result<Vec<AirWing>, D::Error>
where
    D: Deserializer<'de>,
{
    #[derive(JominiDeserialize)]
    struct AirForce {
        #[jomini(alias = "air_wing_pool", duplicated)]
        pools: Vec<Pool>,
    }

    #[derive(JominiDeserialize)]
    struct Pool {
        #[jomini(duplicated)]
        air_wings: Vec<AirWing>,
    }

    struct AirWingsVisitor;

    impl<'de> de::Visitor<'de> for AirWingsVisitor {
        type Value = Vec<AirWing>;

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("a map of country tags to air forces")
        }

        fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
        where
            A: de::MapAccess<'de>,
        {
            let mut wings = Vec::new();
            while let Some((_, air_force)) = map.next_entry::<de::IgnoredAny, AirForce>()? {
                wings.extend(air_force.pools.into_iter().flat_map(|x| x.air_wings));
            }
            Ok(wings)
        }
    }

    deserializer.deserialize_map(AirWingsVisitor)
}

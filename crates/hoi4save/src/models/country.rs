use super::{CountryReports, Diplomacy, Units};
use crate::{
    de::{deserialize_hashmap_f64, empty_string_is_none, empty_tag_is_none},
    CountryTag,
};
use jomini::JominiDeserialize;
use serde::{de, Deserialize, Deserializer, Serialize};
use std::{collections::HashMap, fmt};

#[derive(JominiDeserialize, Debug, Clone, Serialize)]
pub struct Country {
    #[jomini(default)]
    pub stability: f64,
    #[jomini(default)]
    pub war_support: f64,
    #[jomini(default, deserialize_with = "deserialize_hashmap_f64")]
    pub variables: HashMap<String, f64>,

    /// The cosmetic tag that changes the name, flag, and color of the
    /// country. It is `None` when the country has no cosmetic tag.
    #[jomini(default, deserialize_with = "empty_string_is_none")]
    pub cosmetic_tag: Option<String>,

    /// The country that this one split from. The game reuses the tags of
    /// such countries (`D01`, `D02`, ...), so one tag can be different
    /// countries at different dates of a campaign.
    #[jomini(default, deserialize_with = "empty_tag_is_none")]
    pub original_tag: Option<CountryTag>,

    /// The state id of the capital. Countries that do not exist on the map
    /// can also have a capital. To find the countries on the map, use the
    /// state owners.
    #[jomini(default)]
    pub capital: u32,

    /// The state id of the capital at the start. `capital` moves when the
    /// enemy takes it.
    #[jomini(default)]
    pub original_capital: u32,

    /// Whether the game counts the country as a major power at this date
    #[jomini(default)]
    pub major: bool,

    #[jomini(default)]
    pub politics: Option<Politics>,

    #[jomini(default)]
    pub diplomacy: Diplomacy,

    #[jomini(default)]
    pub units: Units,

    #[jomini(default)]
    pub production: Production,

    #[jomini(default)]
    pub fuel_status: FuelStatus,

    pub country_reports: Option<CountryReports>,
}

#[derive(JominiDeserialize, Debug, Clone, Serialize)]
pub struct Politics {
    /// The ideology group of the party that rules the country (eg: fascism)
    #[jomini(default)]
    pub ruling_party: Option<String>,

    /// The laws, together with the advisers, companies, and national spirits.
    /// The game files tell which is which.
    #[jomini(default)]
    pub ideas: Vec<String>,
}

#[derive(JominiDeserialize, Debug, Default, Clone, Serialize)]
pub struct Production {
    #[jomini(default, duplicated)]
    pub military_lines: Vec<ProductionLine>,
    #[jomini(default, duplicated)]
    pub naval_lines: Vec<ProductionLine>,
}

#[derive(JominiDeserialize, Debug, Clone, Serialize)]
pub struct ProductionLine {
    /// Empty in older saves (for example, 1.10), which do not write what a
    /// line lacks.
    #[jomini(default, deserialize_with = "deserialize_line_resources")]
    pub resources: Vec<LineResource>,
}

#[derive(Debug, Clone, Serialize)]
pub struct LineResource {
    pub resource: String,

    /// The units that the line lacks, not the units that it uses
    pub need: f64,
}

/// A line has three slots, `{ { resource=steel need=2 } { } { } }`, and leaves
/// some unused. Older saves write `{ steel=20 }` or `{ steel={ 20 0 } }`, which
/// do not say what the line lacks.
fn deserialize_line_resources<'de, D>(deserializer: D) -> Result<Vec<LineResource>, D::Error>
where
    D: Deserializer<'de>,
{
    match deserializer.deserialize_any(ItemVisitor)? {
        Item::Resources(resources) => Ok(resources),
        Item::Name(_) | Item::Number => Ok(Vec::new()),
    }
}

/// The resources of a line, one of its slots, or a name or number in it
enum Item {
    Resources(Vec<LineResource>),
    Name(String),
    Number,
}

impl<'de> Deserialize<'de> for Item {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        // A binary save does not tell a slot from a list
        deserializer.deserialize_map(ItemVisitor)
    }
}

struct ItemVisitor;

impl<'de> de::Visitor<'de> for ItemVisitor {
    type Value = Item;

    fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
        formatter.write_str("the resources of a production line")
    }

    fn visit_seq<A: de::SeqAccess<'de>>(self, mut seq: A) -> Result<Item, A::Error> {
        let mut resources = Vec::new();
        while let Some(item) = seq.next_element()? {
            if let Item::Resources(slot) = item {
                resources.extend(slot);
            }
        }
        Ok(Item::Resources(resources))
    }

    fn visit_map<A: de::MapAccess<'de>>(self, mut map: A) -> Result<Item, A::Error> {
        let mut resource = None;
        let mut need = 0.0;
        while let Some(key) = map.next_key()? {
            match key {
                Item::Name(x) if x == "resource" => resource = Some(map.next_value()?),
                Item::Name(x) if x == "need" => need = map.next_value()?,
                _ => drop(map.next_value::<de::IgnoredAny>()?),
            }
        }
        let resource = resource.map(|resource| LineResource { resource, need });
        Ok(Item::Resources(resource.into_iter().collect()))
    }

    fn visit_str<E>(self, name: &str) -> Result<Item, E> {
        Ok(Item::Name(name.to_string()))
    }

    fn visit_f64<E>(self, _: f64) -> Result<Item, E> {
        Ok(Item::Number)
    }
}

#[derive(JominiDeserialize, Debug, Default, Clone, Serialize)]
pub struct FuelStatus {
    #[jomini(default)]
    pub fuel: f64,
    #[jomini(default)]
    pub max_fuel: f64,
}

use super::{CountryReports, Diplomacy, StateId, Units};
use crate::{
    de::{deserialize_id, empty_string_is_none, empty_tag_is_none},
    CountryTag,
};
use jomini::JominiDeserialize;
use serde::{de, Deserialize, Deserializer, Serialize};
use std::fmt;

#[derive(JominiDeserialize, Debug, Clone, Serialize)]
pub struct Country {
    #[jomini(default)]
    pub stability: f64,
    #[jomini(default)]
    pub war_support: f64,

    /// The cosmetic tag that changes the name, flag, and color of the
    /// country. It is `None` when the country has no cosmetic tag.
    #[jomini(default, deserialize_with = "empty_string_is_none")]
    pub cosmetic_tag: Option<String>,

    /// The country that this one split from. The game reuses the tags of
    /// such countries (`D01`, `D02`, ...), so one tag can be different
    /// countries at different dates of a campaign.
    #[jomini(default, deserialize_with = "empty_tag_is_none")]
    pub original_tag: Option<CountryTag>,

    /// The state with the capital. Countries that do not exist on the map can
    /// also have a capital. To find the countries on the map, use the state
    /// owners.
    #[jomini(default, deserialize_with = "deserialize_id")]
    pub capital: Option<StateId>,

    /// The state with the capital at the start of the campaign. `capital`
    /// changes when an enemy takes that state.
    #[jomini(default, deserialize_with = "deserialize_id")]
    pub original_capital: Option<StateId>,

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
    /// The resources that the line uses, and how much of each it lacks. Empty in
    /// older saves (for example, 1.10), which record only what a line uses.
    #[jomini(default, deserialize_with = "deserialize_line_resources")]
    pub resources: Vec<LineResource>,
}

#[derive(Debug, Clone, Serialize)]
pub struct LineResource {
    pub resource: String,

    /// The units that the line lacks, not the units that it uses. 0 when it has
    /// enough.
    pub need: f64,
}

/// Newer saves write three slots, of which some are empty:
/// `{ { resource=steel need=2 } { } { } }`. Older saves write what the line
/// uses, `{ steel=20 }` or `{ steel={ 20 0 } }`, and this skips it.
fn deserialize_line_resources<'de, D>(deserializer: D) -> Result<Vec<LineResource>, D::Error>
where
    D: Deserializer<'de>,
{
    match deserializer.deserialize_any(ItemVisitor)? {
        Item::Resources(resources) => Ok(resources),
        Item::ResourceKey | Item::NeedKey | Item::Other => Ok(Vec::new()),
    }
}

/// Anything inside the resources of a line. A binary save starts a list and a
/// map in the same way, so one type has to read them all.
enum Item {
    /// A slot, or a list of them
    Resources(Vec<LineResource>),
    ResourceKey,
    NeedKey,
    /// Another key, or a number
    Other,
}

impl<'de> Deserialize<'de> for Item {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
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
                Item::ResourceKey => resource = Some(map.next_value()?),
                Item::NeedKey => need = map.next_value()?,
                Item::Resources(_) | Item::Other => drop(map.next_value::<de::IgnoredAny>()?),
            }
        }
        let resource = resource.map(|resource| LineResource { resource, need });
        Ok(Item::Resources(resource.into_iter().collect()))
    }

    fn visit_str<E>(self, key: &str) -> Result<Item, E> {
        Ok(match key {
            "resource" => Item::ResourceKey,
            "need" => Item::NeedKey,
            _ => Item::Other,
        })
    }

    fn visit_f64<E>(self, _: f64) -> Result<Item, E> {
        Ok(Item::Other)
    }
}

#[derive(JominiDeserialize, Debug, Default, Clone, Serialize)]
pub struct FuelStatus {
    #[jomini(default)]
    pub fuel: f64,
    #[jomini(default)]
    pub max_fuel: f64,
}

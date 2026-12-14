mod alternating_key_values;
mod country_history;
mod gameplay_settings;
mod government_mechanic;
mod leader_kind;
mod ledger_vec;
mod list_overflow_byte;
mod map_capacity;
mod map_pair;
mod province_event_value;
mod province_history;
mod relations;
mod token_bool;
mod trade_node;
mod vec_pair;
mod war_history;
mod yes_map;

pub(crate) use alternating_key_values::*;
pub(crate) use ledger_vec::*;
pub(crate) use list_overflow_byte::*;
pub(crate) use map_capacity::*;
pub(crate) use map_pair::*;
pub(crate) use relations::*;
pub(crate) use token_bool::*;
pub use vec_pair::*;
pub(crate) use yes_map::*;

use crate::models::WarOutcome;
use crate::CountryTag;
use serde::{Deserialize, Deserializer};

pub(crate) fn empty_string_is_none<'de, D>(deserializer: D) -> Result<Option<String>, D::Error>
where
    D: Deserializer<'de>,
{
    let s = String::deserialize(deserializer)?;
    if s.is_empty() {
        Ok(None)
    } else {
        Ok(Some(s))
    }
}

/// Reads the `---` tag as `None`
pub(crate) fn none_tag_is_none<'de, D>(deserializer: D) -> Result<Option<CountryTag>, D::Error>
where
    D: Deserializer<'de>,
{
    let tag = CountryTag::deserialize(deserializer)?;
    Ok(Some(tag).filter(CountryTag::is_some))
}

/// Reads a war's `outcome`; a value outside 1 to 3 is `None` instead of an error
pub(crate) fn deserialize_war_outcome<'de, D>(
    deserializer: D,
) -> Result<Option<WarOutcome>, D::Error>
where
    D: Deserializer<'de>,
{
    Ok(match i32::deserialize(deserializer)? {
        1 => Some(WarOutcome::WhitePeace),
        2 => Some(WarOutcome::AttackerWon),
        3 => Some(WarOutcome::DefenderWon),
        _ => None,
    })
}

use crate::{de::empty_tag_is_none, CountryTag, Hoi4Date};
use jomini::JominiDeserialize;
use serde::{Deserialize, Deserializer, Serialize};

#[derive(JominiDeserialize, Debug, Default, Clone, Serialize)]
pub struct ShipLosses {
    #[jomini(default, alias = "sunk_ship", duplicated)]
    pub ships: Vec<SunkShip>,
}

#[derive(JominiDeserialize, Debug, Clone, Serialize)]
pub struct SunkShip {
    pub date: Hoi4Date,

    /// The country that lost the ship
    pub country: CountryTag,

    #[jomini(default, deserialize_with = "empty_tag_is_none")]
    pub killer_country: Option<CountryTag>,
}

#[derive(JominiDeserialize, Debug, Default, Clone, Serialize)]
pub struct ConvoyLosses {
    #[jomini(default, alias = "sunk_convoy", duplicated)]
    pub convoys: Vec<SunkConvoys>,
}

/// The convoys of `owner` that `killer_country` sank in one month
#[derive(JominiDeserialize, Debug, Clone, Serialize)]
pub struct SunkConvoys {
    pub month: Month,

    /// The country that lost the convoys
    pub owner: CountryTag,

    #[jomini(default, deserialize_with = "empty_tag_is_none")]
    pub killer_country: Option<CountryTag>,

    #[jomini(default)]
    pub convoys: u32,
}

/// A month of a year. The save writes it as the number of months since year 0.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize)]
pub struct Month {
    pub year: i16,
    /// 1 for January
    pub month: u8,
}

impl<'de> Deserialize<'de> for Month {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        let months = u16::deserialize(deserializer)?;
        Ok(Month {
            year: (months / 12) as i16,
            month: (months % 12) as u8 + 1,
        })
    }
}

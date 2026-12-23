use crate::models::{CountryId, de::deserialize_entries};
use arena_serde::ArenaDeserialize;

/// The estates of every country.
#[derive(Debug, Default, PartialEq, ArenaDeserialize)]
pub struct EstateManager<'bump> {
    /// One entry for each country and estate, also where the estate does not
    /// exist in the country.
    #[arena(default, deserialize_with = "deserialize_entries")]
    pub database: &'bump [Estate],
}

/// One estate of one country.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Estate {
    pub country: CountryId,
    pub kind: EstateKind,
    /// The tax that the estate paid to its country in the last closed month,
    /// in ducats. The estates of a country add up to
    /// [`models::Country::last_months_tax_income`](crate::models::Country::last_months_tax_income).
    ///
    /// The save never writes 0. Since 1.2, `None` means that the estate paid
    /// nothing. 1.0 does not record the tax, so there it is `None` for every
    /// estate.
    pub paid_taxes: Option<f64>,
}

impl<'bump> ArenaDeserialize<'bump> for Estate {
    fn deserialize_in_arena<'de, D>(
        deserializer: D,
        allocator: &'bump arena_serde::Arena,
    ) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        #[derive(ArenaDeserialize)]
        struct EstateRaw {
            #[arena(default)]
            country: CountryId,
            estate_type: EstateKind,
            #[arena(default)]
            last_month: LastMonth,
        }

        #[derive(Default, ArenaDeserialize)]
        struct LastMonth {
            paid_taxes: Option<f64>,
        }

        let raw = EstateRaw::deserialize_in_arena(deserializer, allocator)?;
        Ok(Estate {
            country: raw.country,
            kind: raw.estate_type,
            paid_taxes: raw.last_month.paid_taxes,
        })
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, ArenaDeserialize)]
pub enum EstateKind {
    /// It pays no taxes, and locations have no tax base for it.
    #[arena(rename = "crown_estate")]
    Crown,
    #[arena(rename = "nobles_estate")]
    Nobles,
    #[arena(rename = "clergy_estate")]
    Clergy,
    #[arena(rename = "burghers_estate")]
    Burghers,
    #[arena(rename = "peasants_estate")]
    Peasants,
    #[arena(rename = "dhimmi_estate")]
    Dhimmi,
    #[arena(rename = "tribes_estate")]
    Tribes,
    #[arena(rename = "cossacks_estate")]
    Cossacks,
    #[arena(other)]
    Other,
}

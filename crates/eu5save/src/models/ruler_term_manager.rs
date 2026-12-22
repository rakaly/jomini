use crate::{
    Eu5Date,
    models::{CharacterId, CountryId, de::deserialize_entries},
};
use arena_serde::ArenaDeserialize;

/// Every reign in the countries and international organizations, also those
/// before the start of the campaign.
///
/// The regencies of a country are not here, so its reigns can have gaps. The
/// current one, and the start of the latest, are in
/// [`models::Government`](crate::models::Government).
#[derive(Debug, Default, PartialEq, ArenaDeserialize)]
pub struct RulerTermManager<'bump> {
    /// The terms of a country are not in order of date, so sort by `start_date`.
    #[arena(default, deserialize_with = "deserialize_entries")]
    pub database: &'bump [RulerTerm],
}

/// The time that a ruler was in power, or an organization was led by a country
/// or by a regency such as an interregnum.
///
/// A country with a ruler has exactly one term that names the ruler and has no
/// `end_date`. Its `start_date` is the start of the reign.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct RulerTerm {
    /// The country that was ruled. `None` for the term of an organization.
    pub country: Option<CountryId>,
    /// Always there for a country. `None` for an organization without a
    /// character at its head.
    pub ruler: Option<CharacterId>,
    pub start_date: Option<Eu5Date>,
    pub end_date: Option<Eu5Date>,
}

impl<'bump> ArenaDeserialize<'bump> for RulerTerm {
    fn deserialize_in_arena<'de, D>(
        deserializer: D,
        allocator: &'bump arena_serde::Arena,
    ) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        #[derive(ArenaDeserialize)]
        struct TermRaw {
            #[arena(default)]
            ruler: Ruler,
            ruled_type: Option<RuledKind>,
            ruled: Option<CountryId>,
            start_date: Option<Eu5Date>,
            end_date: Option<Eu5Date>,
        }

        #[derive(PartialEq, ArenaDeserialize)]
        enum RuledKind {
            Country,
            #[arena(other)]
            Other,
        }

        #[derive(Default, ArenaDeserialize)]
        struct Ruler {
            // A list with one entry in every save seen.
            #[arena(default)]
            characters: Vec<RulerCharacter>,
        }

        #[derive(serde::Deserialize)]
        struct RulerCharacter {
            character: Option<CharacterId>,
        }

        let raw = TermRaw::deserialize_in_arena(deserializer, allocator)?;
        Ok(RulerTerm {
            country: raw
                .ruled
                .filter(|_| raw.ruled_type == Some(RuledKind::Country)),
            ruler: raw.ruler.characters.first().and_then(|x| x.character),
            start_date: raw.start_date,
            end_date: raw.end_date,
        })
    }
}

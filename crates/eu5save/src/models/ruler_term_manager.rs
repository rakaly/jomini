use crate::{
    Eu5Date,
    models::{
        CharacterId, CountryId,
        de::{Maybe, collect_pairs},
    },
};
use arena_serde::ArenaDeserialize;
use serde::Deserializer;

/// Every reign in the countries, also those before the start of the campaign.
///
/// The regencies of a country are not here, so its reigns can have gaps. The
/// current one, and the start of the latest, are in
/// [`models::Government`](crate::models::Government).
#[derive(Debug, Default, PartialEq, ArenaDeserialize)]
pub struct RulerTermManager<'bump> {
    /// Sorted by country, and then by end date, with the open reign last.
    #[arena(default, deserialize_with = "deserialize_terms")]
    pub database: &'bump [RulerTerm],
}

impl<'bump> RulerTermManager<'bump> {
    /// The reigns in a country, oldest first.
    pub fn terms(&self, country: CountryId) -> &'bump [RulerTerm] {
        let start = self.database.partition_point(|x| x.country < country);
        let terms = &self.database[start..];
        &terms[..terms.partition_point(|x| x.country == country)]
    }

    /// The reign that goes on, which is that of
    /// [`Government::ruler`](crate::models::Government::ruler). `None` for a
    /// country without a ruler, as in most regencies.
    pub fn open_term(&self, country: CountryId) -> Option<&'bump RulerTerm> {
        // Every country with a ruler has exactly one in the saves seen.
        self.terms(country).iter().rfind(|x| x.end_date.is_none())
    }
}

/// The time that a ruler was in power in a country.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct RulerTerm {
    pub country: CountryId,
    /// Recorded in every save seen, as is `start_date`.
    pub ruler: Option<CharacterId>,
    pub start_date: Option<Eu5Date>,
    /// `None` while the reign goes on. It can be the day of `start_date`, and in
    /// a few reigns it is even before it.
    pub end_date: Option<Eu5Date>,
}

/// Leaves out the terms of international organizations, which are led by a
/// country or by a regency such as an interregnum.
fn deserialize_terms<'de, 'bump, D>(
    deserializer: D,
    allocator: &'bump arena_serde::Arena,
) -> Result<&'bump [RulerTerm], D::Error>
where
    D: Deserializer<'de>,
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

    let terms: Vec<(u32, Maybe<TermRaw>)> = collect_pairs(deserializer, allocator)?;
    let mut terms: Vec<_> = terms
        .into_iter()
        .filter_map(|(_, term)| term.into_value())
        .filter(|term| term.ruled_type == Some(RuledKind::Country))
        .filter_map(|term| {
            Some(RulerTerm {
                country: term.ruled?,
                ruler: term.ruler.characters.first().and_then(|x| x.character),
                start_date: term.start_date,
                end_date: term.end_date,
            })
        })
        .collect();
    // By end, as a reign can end at once and have the start of the next one, or
    // a later start.
    terms.sort_by_key(|x| (x.country, x.end_date.is_none(), x.end_date, x.start_date));
    Ok(allocator.alloc_slice_copy(&terms))
}

#[cfg(test)]
mod tests {
    use super::*;
    use jomini::{TextDeserializer, Utf8Encoding};

    #[test]
    fn terms_of_countries() {
        let data = "database={
            0={ ruler={ characters={ { character=30 } } } ruled_type=Country ruled=5
                start_date=1400.1.1 }
            1=none
            2={ ruler={ characters={ { character=10 } } } ruled_type=Country ruled=5
                start_date=1337.4.1 end_date=1360.2.3 }
            3={ ruler={ countries={ 5 } } ruled_type=InternationalOrganization ruled=5
                start_date=1410.1.1 }
            4={ ruler={ characters={ { character=40 } } } ruled_type=Country ruled=3
                start_date=1337.4.1 end_date=1380.1.1 }
            16777221={ ruler={ characters={ { character=20 } } } ruled_type=Country ruled=5
                start_date=1360.2.3 end_date=1399.1.1 }
            6={ ruler={ characters={ { character=29 } } } ruled_type=Country ruled=5
                start_date=1400.1.1 end_date=1400.1.1 }
            7={ ruler={ characters={ { character=19 } } } ruled_type=Country ruled=5
                start_date=1360.5.1 end_date=1360.2.3 }
        }";
        let arena = arena_serde::Arena::new();
        let mut deserializer = TextDeserializer::from_slice(data.as_bytes(), Utf8Encoding::new());
        let manager = RulerTermManager::deserialize_in_arena(&mut deserializer, &arena).unwrap();
        let rulers = |country| {
            let terms = manager.terms(CountryId::new(country)).iter();
            terms.map(|x| x.ruler.unwrap().value()).collect::<Vec<_>>()
        };
        assert_eq!(rulers(5), [10, 19, 20, 29, 30]);
        assert_eq!(rulers(3), [40]);
        assert!(rulers(4).is_empty());
        let open = manager.open_term(CountryId::new(5)).unwrap();
        assert_eq!(open.ruler, Some(CharacterId::new(30)));
        assert_eq!(manager.open_term(CountryId::new(3)), None);
    }
}

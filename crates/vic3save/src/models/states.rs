use super::{CountryId, PopStatistics, id};
use arena_serde::ArenaDeserialize;

id!(StateId);

id!(
    /// Numbered by the game when it loads the map, so the game files do not
    /// contain it.
    ProvinceId
);

/// The part of a state region that one country owns.
#[derive(Debug, PartialEq, ArenaDeserialize)]
pub struct State<'bump> {
    /// The key of the state region, such as `STATE_MINSK`.
    pub region: &'bump str,
    /// `None` for what is left of a state after another one took its provinces.
    /// Its population is still filled in, so leave it out of totals and ranks.
    pub country: Option<CountryId>,
    pub provinces: StateProvinces<'bump>,
    pub pop_statistics: PopStatistics<'bump>,
    pub naming_data: Option<StateNaming<'bump>>,
}

#[derive(Debug, Clone, Copy, PartialEq, ArenaDeserialize)]
pub struct StateNaming<'bump> {
    /// The localization key of a name for the culture of the state, such as
    /// `STATE_MINSK_russian`. Without it, the state has the name of its region.
    pub localized_name: Option<&'bump str>,
}

#[derive(Debug, PartialEq, ArenaDeserialize)]
pub struct StateProvinces<'bump> {
    /// Pairs of a province and how many more follow it. Empty for a state
    /// without a country.
    #[arena(default)]
    provinces: &'bump [u32],
}

impl StateProvinces<'_> {
    pub fn iter(&self) -> impl Iterator<Item = ProvinceId> {
        let (runs, _) = self.provinces.as_chunks::<2>();
        runs.iter()
            .flat_map(|&[first, more]| first..=first.saturating_add(more))
            .map(ProvinceId::new)
    }
}

use crate::{Eu5Date, models::CountryId};
use arena_serde::ArenaDeserialize;

#[derive(Debug, Default, PartialEq, ArenaDeserialize)]
pub struct GreatPowerManager<'bump> {
    /// The great powers, in no order. Rank and points are in
    /// [`models::Country`](crate::models::Country).
    #[arena(default)]
    pub members: &'bump [GreatPower],
    #[arena(default)]
    pub hegemons: Hegemons,
}

#[derive(Debug, Clone, Copy, PartialEq, ArenaDeserialize)]
pub struct GreatPower {
    pub country: CountryId,
    /// Since when the country is a great power.
    pub date: Option<Eu5Date>,
}

/// The hegemon of each kind, always a great power. `None` when nobody is: no
/// save dated before 1437 has a hegemon. The country
/// with the largest figures is not always the hegemon.
#[derive(Debug, Default, Clone, Copy, PartialEq, ArenaDeserialize)]
pub struct Hegemons {
    #[arena(alias = "economic_hegemon")]
    pub economic: Option<Hegemon>,
    #[arena(alias = "naval_hegemon")]
    pub naval: Option<Hegemon>,
    #[arena(alias = "military_hegemon")]
    pub military: Option<Hegemon>,
    #[arena(alias = "diplomatic_hegemon")]
    pub diplomatic: Option<Hegemon>,
    #[arena(alias = "cultural_hegemon")]
    pub cultural: Option<Hegemon>,
}

#[derive(Debug, Clone, Copy, PartialEq, ArenaDeserialize)]
pub struct Hegemon {
    pub country: CountryId,
    /// Since when the country is the hegemon. Not recorded in 1.0.
    pub start_date: Option<Eu5Date>,
}

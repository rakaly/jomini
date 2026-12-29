use super::{CountryId, CultureId, StateId, id};
use crate::{Vic3Date, WholeNumber};
use arena_serde::ArenaDeserialize;
use pdx_save::deserialize_pairs;

id!(WarId);
id!(PlayId);
id!(CombatUnitId);

#[derive(Debug, PartialEq, ArenaDeserialize)]
pub struct War<'bump> {
    /// The war is over. The save keeps its dates, and usually drops its
    /// participants and its [play](DiplomaticPlay).
    #[arena(default)]
    pub dead: bool,
    pub start_date: Option<Vic3Date>,
    /// The countries that still fight. One that made a separate peace is only in
    /// the [casualties](DiplomaticPlay::casualties).
    #[arena(default)]
    pub war_participants: &'bump [WarParticipant],
}

#[derive(Debug, Clone, Copy, PartialEq, ArenaDeserialize)]
pub struct WarParticipant {
    pub country: CountryId,
}

/// A demand of one country on another, which becomes a war if neither side backs
/// down.
#[derive(Debug, PartialEq, ArenaDeserialize)]
pub struct DiplomaticPlay<'bump> {
    /// The key of what the initiator demands, such as `dp_annex_war`.
    #[arena(rename = "type")]
    pub kind: &'bump str,
    pub initiator: CountryId,
    pub target: CountryId,
    /// The state that the demand is about. Some kinds of demand have none, and
    /// others name one that says nothing.
    pub state: Option<StateId>,
    /// Before the war starts, this is an ID that no war has.
    pub war: Option<WarId>,
    #[arena(default)]
    pub casualties: &'bump [Casualties<'bump>],
}

/// The dead and the wounded of a country in a war.
#[derive(Debug, PartialEq, ArenaDeserialize)]
pub struct Casualties<'bump> {
    pub country: CountryId,
    #[arena(default, deserialize_with = "deserialize_pairs")]
    casualties_from_attrition_by_culture: &'bump [(CultureId, WholeNumber)],
    #[arena(default, deserialize_with = "deserialize_pairs")]
    casualties_from_battles_by_culture: &'bump [(CultureId, WholeNumber)],
    /// Version 1.1 has sums in place of the lists.
    #[arena(default)]
    casualties_attrition: WholeNumber,
    #[arena(default)]
    casualties_battle: WholeNumber,
}

impl Casualties<'_> {
    pub fn total(&self) -> i64 {
        self.casualties_from_attrition_by_culture
            .iter()
            .chain(self.casualties_from_battles_by_culture)
            .map(|(_, people)| people.0)
            .chain([self.casualties_attrition.0, self.casualties_battle.0])
            .sum()
    }
}

/// A battalion of an army. Marines are here, and ships are not.
#[derive(Debug, Clone, Copy, PartialEq, ArenaDeserialize)]
pub struct CombatUnit {
    /// `None` for a unit that is about to be removed.
    pub country: Option<CountryId>,
}

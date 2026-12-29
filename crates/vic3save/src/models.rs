//! The countries, states, pops, buildings and wars of a save, in an arena.
//!
//! A pop and a building keep only what the figures of a country need. A model
//! takes 16 MB for an observed game of 1882, and 105 MB for a game that two
//! people played until 1936, as the country of a player has weekly values.
//!
//! ```no_run
//! use arena_serde::{Arena, ArenaDeserialize};
//! use vic3save::{
//!     BasicTokenResolver, SaveContentKind, Vic3BinaryDeserialization, Vic3File, models::Gamestate,
//! };
//!
//! # fn main() -> Result<(), Box<dyn std::error::Error>> {
//! let file = Vic3File::from_file(std::fs::File::open("save.v3")?)?;
//! let tokens = BasicTokenResolver::from_text_lines(&std::fs::read("vic3.txt")?[..])?;
//! let arena = Arena::new();
//! let save = match file.gamestate()? {
//!     SaveContentKind::Text(mut x) => {
//!         Gamestate::deserialize_in_arena(&mut x.deserializer(), &arena)?
//!     }
//!     SaveContentKind::Binary(mut x) => {
//!         Gamestate::deserialize_in_arena(&mut x.deserializer(&tokens), &arena)?
//!     }
//! };
//! for (_, state) in save.states.iter() {
//!     let owner = state.country.and_then(|x| save.country_manager.database.get(x));
//!     println!("{} {:?}", state.region, owner.map(|x| x.definition));
//! }
//! # Ok(())
//! # }
//! ```

mod color;
mod countries;
mod economy;
mod markets;
mod states;
mod wars;

pub use color::Color;
pub use countries::*;
pub use economy::*;
pub use markets::*;
pub use pdx_save::SlotDatabase;
pub use states::*;
pub use wars::*;

use crate::Vic3Date;
use arena_serde::{Arena, ArenaDeserialize};
use serde::Deserializer;

macro_rules! id {
    ($(#[$meta:meta])* $name:ident) => {
        $(#[$meta])*
        #[derive(
            Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, serde::Deserialize, ArenaDeserialize,
        )]
        #[serde(transparent)]
        pub struct $name(u32);

        impl $name {
            #[inline]
            pub fn new(id: u32) -> Self {
                $name(id)
            }

            #[inline]
            pub fn value(self) -> u32 {
                self.0
            }
        }

        impl From<$name> for u32 {
            fn from(id: $name) -> u32 {
                id.0
            }
        }
    };
}
pub(crate) use id;

#[derive(Debug, PartialEq, ArenaDeserialize)]
pub struct Gamestate<'bump> {
    #[arena(alias = "meta_data")]
    pub metadata: Metadata<'bump>,
    /// The same in all saves of a campaign. IDs of countries and states can be
    /// compared between saves only when this is equal.
    pub playthrough_id: &'bump str,
    pub country_manager: CountryManager<'bump>,
    #[arena(deserialize_with = "deserialize_database")]
    pub states: SlotDatabase<'bump, StateId, State<'bump>>,
    /// Every country that is not [dead](Country::dead), in no order.
    #[arena(deserialize_with = "deserialize_rankings")]
    pub country_rankings: &'bump [CountryRanking],
    #[arena(deserialize_with = "deserialize_database")]
    pub pacts: SlotDatabase<'bump, PactId, Pact<'bump>>,
    #[arena(deserialize_with = "deserialize_database")]
    pub pops: SlotDatabase<'bump, PopId, Pop>,
    #[arena(alias = "building_manager", deserialize_with = "deserialize_database")]
    pub buildings: SlotDatabase<'bump, BuildingId, Building<'bump>>,
    #[arena(alias = "market_manager", default)]
    pub markets: Markets<'bump>,
    #[arena(alias = "war_manager", deserialize_with = "deserialize_database")]
    pub wars: SlotDatabase<'bump, WarId, War<'bump>>,
    #[arena(deserialize_with = "deserialize_database")]
    pub diplomatic_plays: SlotDatabase<'bump, PlayId, DiplomaticPlay<'bump>>,
    /// Empty in saves of older versions, such as 1.1, which have armies of another form.
    #[arena(
        alias = "new_combat_unit_manager",
        default,
        deserialize_with = "deserialize_database"
    )]
    pub combat_units: SlotDatabase<'bump, CombatUnitId, CombatUnit>,
    /// Empty in the save of an observed game, and in saves of older versions, such as
    /// 1.1. Two players can share a country.
    #[arena(
        alias = "player_manager",
        default,
        deserialize_with = "deserialize_database"
    )]
    pub players: SlotDatabase<'bump, PlayerId, Player<'bump>>,
    /// Those who have played until now. It can lack one of [`players`](Self::players)
    /// who joined a short time ago, and has all of them in an autosave of a
    /// multiplayer game without `players`.
    #[arena(default)]
    pub previous_played: &'bump [PreviousPlayer<'bump>],
}

#[derive(Debug, PartialEq, ArenaDeserialize)]
pub struct Metadata<'bump> {
    pub version: &'bump str,
    pub game_date: Vic3Date,
    /// The names of the mods that the save was played with
    #[arena(default)]
    pub mods: &'bump [&'bump str],
}

id!(PlayerId);

#[derive(Debug, PartialEq, ArenaDeserialize)]
pub struct Player<'bump> {
    pub user: &'bump str,
    pub country: CountryId,
}

#[derive(Debug, PartialEq, ArenaDeserialize)]
pub struct PreviousPlayer<'bump> {
    /// The same as [`Player::user`]
    pub name: &'bump str,
    /// The same as [`Player::country`]
    #[arena(rename = "idtype")]
    pub country: CountryId,
}

id!(PactId);

/// An agreement or an attitude between two countries, such as an embargo.
///
/// A pact whose action is a subject type (`puppet`, `dominion`, ...) is the
/// only record of who the overlord of a country is.
#[derive(Debug, PartialEq)]
pub struct Pact<'bump> {
    pub targets: PactTargets,
    pub action: &'bump str,
}

impl<'bump> ArenaDeserialize<'bump> for Pact<'bump> {
    fn deserialize_in_arena<'de, D: Deserializer<'de>>(
        deserializer: D,
        arena: &'bump Arena,
    ) -> Result<Self, D::Error> {
        #[derive(ArenaDeserialize)]
        struct Fields<'bump> {
            action: &'bump str,
            targets: Option<PactTargets>,
            // Older versions, such as 1.1, have the two beside the action.
            first: Option<CountryId>,
            second: Option<CountryId>,
        }
        let fields = Fields::deserialize_in_arena(deserializer, arena)?;
        let beside = || {
            Some(PactTargets {
                first: fields.first?,
                second: fields.second?,
            })
        };
        let targets = fields.targets.or_else(beside);
        Ok(Pact {
            targets: targets.ok_or_else(|| serde::de::Error::missing_field("targets"))?,
            action: fields.action,
        })
    }
}

#[derive(Debug, Clone, Copy, PartialEq, ArenaDeserialize)]
pub struct PactTargets {
    /// The overlord, when the pact makes a subject.
    pub first: CountryId,
    /// The subject, when the pact makes one.
    pub second: CountryId,
}

fn deserialize_rankings<'bump, 'de, D: Deserializer<'de>>(
    deserializer: D,
    arena: &'bump Arena,
) -> Result<&'bump [CountryRanking], D::Error> {
    #[derive(ArenaDeserialize)]
    struct CountryRankings<'bump> {
        country_rankings: &'bump [CountryRanking],
    }
    CountryRankings::deserialize_in_arena(deserializer, arena).map(|x| x.country_rankings)
}

/// Reads the database of a manager, `{ database={ ... } }`.
fn deserialize_database<'bump, 'de, D, Id, T>(
    deserializer: D,
    arena: &'bump Arena,
) -> Result<SlotDatabase<'bump, Id, T>, D::Error>
where
    D: Deserializer<'de>,
    Id: ArenaDeserialize<'bump> + Copy + 'bump,
    T: ArenaDeserialize<'bump> + 'bump,
    u32: From<Id>,
{
    #[derive(ArenaDeserialize)]
    struct Manager<'bump, Id, T>
    where
        Id: ArenaDeserialize<'bump> + Copy + 'bump,
        T: ArenaDeserialize<'bump> + 'bump,
        u32: From<Id>,
    {
        database: SlotDatabase<'bump, Id, T>,
    }
    Manager::deserialize_in_arena(deserializer, arena).map(|x| x.database)
}

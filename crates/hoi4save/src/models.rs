use crate::{
    de::{
        deserialize_id_keys, deserialize_id_map, deserialize_level, deserialize_vec_pair,
        empty_string_is_none, empty_tag_is_none,
    },
    CountryTag, Hoi4Date,
};
use jomini::JominiDeserialize;
use serde::Serialize;
use std::collections::HashMap;

mod country;
mod country_reports;
mod diplomacy;
mod losses;
mod units;
mod variables;

pub use country::*;
pub use country_reports::*;
pub use diplomacy::*;
pub use losses::*;
pub use units::*;
pub use variables::*;

#[derive(JominiDeserialize, Debug, Clone, Serialize)]
pub struct Hoi4Save {
    pub player: Option<String>,
    pub date: Hoi4Date,

    /// The game version that wrote the save (eg: "Operation Postern
    /// v1.19.3.0.c01a (5632)")
    #[jomini(default)]
    pub version: Option<String>,

    /// The day on which the campaign began
    pub start_date: Option<Hoi4Date>,

    /// The names of the mods that the save was played with, in alphabetical
    /// order. A mod can change every id, tag and name of the game.
    #[jomini(default)]
    pub mods: Vec<String>,

    /// Shared by all saves of a campaign
    pub game_unique_id: Option<String>,

    /// One entry for each user, so a country that two users play together is
    /// here twice. Newer plaintext saves (for example, 1.19) write the tag
    /// `---`. [`Hoi4Save::players`] resolves it.
    #[jomini(default, deserialize_with = "deserialize_vec_pair")]
    pub player_countries: Vec<(CountryTag, Player)>,

    #[jomini(default, alias = "faction", duplicated)]
    pub factions: Vec<Faction>,

    #[jomini(default, deserialize_with = "deserialize_vec_pair")]
    pub countries: Vec<(CountryTag, Country)>,

    /// The states of the world, keyed by state id. The provinces that make up
    /// each state are not in the save. They come from the game files.
    #[jomini(default, deserialize_with = "deserialize_id_map")]
    pub states: HashMap<u32, State>,

    /// Provinces keyed by province id. Older saves (for example, 1.10) write
    /// all provinces. Newer saves (for example, 1.19) write only some
    /// provinces. Do not use the presence of a province as a signal.
    #[jomini(default, deserialize_with = "deserialize_id_map")]
    pub provinces: HashMap<u32, Province>,

    #[jomini(default)]
    pub weather: Weather,

    /// The air wings of all countries
    #[jomini(
        default,
        alias = "strategic_air",
        deserialize_with = "deserialize_air_wings"
    )]
    pub air_wings: Vec<AirWing>,

    /// The ships sunk in the last 24 months
    #[jomini(default, alias = "history")]
    pub ship_losses: ShipLosses,

    /// The convoys sunk in the last 24 months
    #[jomini(default, alias = "sunk_convoys_history")]
    pub convoy_losses: ConvoyLosses,
}

impl Hoi4Save {
    pub fn country(&self, tag: CountryTag) -> Option<&Country> {
        self.countries
            .iter()
            .find(|(x, _)| *x == tag)
            .map(|(_, country)| country)
    }

    /// The users and the countries that they play. The country is `None` when
    /// a plaintext save with several users hides it.
    pub fn players(&self) -> impl Iterator<Item = (Option<CountryTag>, &Player)> {
        let alone = self.player_countries.len() == 1;
        let saved_by = self.player.as_deref().and_then(|x| x.parse().ok());
        self.player_countries.iter().map(move |(tag, player)| {
            let tag = match tag.as_str() {
                "---" => saved_by.filter(|_| alone),
                _ => Some(*tag),
            };
            (tag, player)
        })
    }
}

#[derive(JominiDeserialize, Debug, Default, Clone, Serialize)]
pub struct Weather {
    /// The ids of all provinces, sea and land, and 0 for no province. They
    /// tell which map the save has, unlike the keys of
    /// [`Hoi4Save::provinces`].
    #[jomini(default, deserialize_with = "deserialize_id_keys")]
    pub provinces: Vec<u32>,
}

#[derive(JominiDeserialize, Debug, Clone, Serialize)]
pub struct Player {
    pub user: String,
}

#[derive(JominiDeserialize, Debug, Clone, Serialize)]
pub struct Faction {
    /// `None` when the template gives the name, as for the Axis of newer saves
    /// (for example, 1.17)
    #[jomini(default, deserialize_with = "empty_string_is_none")]
    pub name: Option<String>,

    /// The key of its template in the game files, such as
    /// `faction_template_axis`. `None` in older saves (for example, 1.16)
    #[jomini(default)]
    pub template: Option<String>,

    /// `None` in older saves (for example, 1.16)
    #[jomini(default)]
    pub color: Option<[u8; 3]>,

    /// The one that leads it is the first.
    #[jomini(default)]
    pub members: Vec<CountryTag>,
}

#[derive(JominiDeserialize, Debug, Clone, Serialize)]
pub struct State {
    /// `None` when it has the name of the game files
    #[jomini(default, deserialize_with = "empty_string_is_none")]
    pub name: Option<String>,

    /// The country that owns the state. An empty tag in the save becomes
    /// `None`.
    #[jomini(default, deserialize_with = "empty_tag_is_none")]
    pub owner: Option<CountryTag>,

    /// The country that controls the state, when it is not the owner. Older
    /// saves (for example, 1.10) do not write this value.
    #[jomini(default, deserialize_with = "empty_tag_is_none")]
    pub controller: Option<CountryTag>,

    #[jomini(default)]
    pub buildings: StateBuildings,
}

#[derive(JominiDeserialize, Debug, Default, Clone, Serialize)]
pub struct StateBuildings {
    #[jomini(default, alias = "industrial_complex")]
    pub civilian_factories: Building,
    #[jomini(default, alias = "arms_factory")]
    pub military_factories: Building,
    #[jomini(default, alias = "dockyard")]
    pub dockyards: Building,
}

#[derive(JominiDeserialize, Debug, Default, Clone, Copy, Serialize)]
pub struct Building {
    /// Includes the damaged levels
    #[jomini(default, deserialize_with = "deserialize_level")]
    pub level: u32,

    /// `None` when the state has no such building, and in older saves (for
    /// example, 1.10)
    pub healthy_levels: Option<u32>,
}

#[derive(JominiDeserialize, Debug, Clone, Serialize)]
pub struct Province {
    /// The name of the city. `None` when it has that of the game files.
    #[jomini(default, deserialize_with = "empty_string_is_none")]
    pub name: Option<String>,

    /// The country that controls the province, when it is different from the
    /// owner of the state. An empty tag in the save becomes `None`.
    #[jomini(default, deserialize_with = "empty_tag_is_none")]
    pub controller: Option<CountryTag>,

    /// The value of the city in the province, or 0 without one
    #[jomini(default)]
    pub victory_points: u32,
}

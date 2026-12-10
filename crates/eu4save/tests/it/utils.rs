use eu4save::{
    models::{Advisor, CountryEvent, Eu4Save},
    Eu4Date,
};
use std::fs::File;

/// Open an EU4 save fixture, fetching it into the cache on first use.
pub fn request_file<S: AsRef<str>>(name: S) -> File {
    pdx_fixtures::request_file("eu4", name.as_ref())
}

/// The monarch, heir, monarch heir, monarch consort, or queen entry named in
/// a country's history on a date.
pub fn history_ruler<'a>(save: &'a Eu4Save, tag: &str, date: &str, name: &str) -> &'a CountryEvent {
    let date = Eu4Date::parse(date).unwrap();
    let (_, country) = save
        .game
        .countries
        .iter()
        .find(|(x, _)| x.as_str() == tag)
        .unwrap();
    country
        .history
        .events
        .iter()
        .filter(|(x, _)| *x == date)
        .map(|(_, event)| event)
        .find(|x| x.as_monarch().is_some_and(|x| x.name == name))
        .unwrap()
}

/// The advisor with an id, which is in the history of some province.
pub fn advisor(save: &Eu4Save, id: u32) -> &Advisor {
    save.game
        .provinces
        .values()
        .flat_map(|x| x.history.advisors.iter())
        .find(|x| x.id.id == id)
        .unwrap()
}

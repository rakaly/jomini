use eu4save::{
    models::{Advisor, CountryEvent, Eu4Save},
    query::Query,
    CountryTag, Eu4Date, ProvinceId,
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

/// Returns the IDs of provinces whose ownership history disagrees with
/// the save. Replays ownership changes and accounts for countries that
/// changed tags before comparing owners on the save date.
pub fn misowned_provinces(query: &Query) -> Vec<ProvinceId> {
    let owners = query.province_owners();
    let nation_events = query.nation_events(&owners);
    let tag_resolver = query.tag_resolver(&nation_events);
    let resolver = tag_resolver.at(query.save().meta.date);
    let mut replayed: Vec<_> = owners.initial.iter().map(|tag| (*tag, None)).collect();
    for change in &owners.changes {
        replayed[usize::from(change.province.as_u16())] = (change.to, Some(change.date));
    }

    let mut result: Vec<_> = (query.save().game.provinces.iter())
        .filter(|(id, province)| {
            let (tag, date) = replayed[usize::from(id.as_u16())];
            let date = date.unwrap_or(query.save().game.start_date);
            let current = resolver.resolve(tag, date).map_or(tag, |x| x.current);
            current != province.owner.unwrap_or(CountryTag::NONE)
        })
        .map(|(id, _)| *id)
        .collect();
    result.sort_unstable();
    result
}

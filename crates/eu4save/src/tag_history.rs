use crate::{
    models::{Country, CountryEvent},
    CountryTag, Eu4Date,
};
use serde::Serialize;
use std::iter::FusedIterator;

/// A country changing its tag, such as Castile forming Spain.
///
/// Fields are ordered so that sorting switches sorts them by date.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize)]
pub struct TagSwitch {
    pub date: Eu4Date,
    pub from: CountryTag,
    pub to: CountryTag,
}

/// The tags that one country held over time.
///
/// A save keys each country by the tag it is stored under, which is not
/// always a tag the country held. When a country takes a tag whose earlier
/// holder is dead, the game swaps their entries: the dead country moves to
/// the slot that the new holder left. So if Sirhind forms Delhi after Delhi
/// was annexed, the old Delhi is stored under SRH.
///
/// The country's history records the date and source of each switch. The
/// destination of a switch is the source of the next one, and the
/// destination of the last is [`TagHistory::latest`].
///
/// A country released into a slot that holds a dead one takes over its
/// earlier tags without a recorded switch: Aden released into the slot of
/// the dead Yemen has YEM as its initial tag and ADE as its latest, with no
/// switch between them.
#[derive(Debug, Clone, Copy)]
pub struct TagHistory<'a> {
    stored: CountryTag,
    country: &'a Country,
}

impl<'a> TagHistory<'a> {
    /// The tag history of a country stored under a tag.
    pub fn new(stored: CountryTag, country: &'a Country) -> Self {
        Self { stored, country }
    }

    /// The tag the country is stored under in the save.
    pub fn stored(&self) -> CountryTag {
        self.stored
    }

    /// The first tag the country is known to have held: the source of its
    /// first switch, or else the first of its `previous_country_tags`.
    pub fn initial(&self) -> CountryTag {
        self.recorded()
            .next()
            .map(|(_, from)| from)
            .or_else(|| self.country.previous_country_tags.first().copied())
            .unwrap_or(self.stored)
    }

    /// The last tag the country held.
    ///
    /// A living country, one with a city, holds the tag it is stored under.
    /// A dead one does too, unless another country took its tag after it
    /// died.
    pub fn latest(&self) -> CountryTag {
        // The `previous_country_tags` of a living country can end with a
        // tag it does not hold, such as CAS listed again after SPA for Rome.
        if self.country.num_of_cities > 0 {
            return self.stored;
        }

        // `previous_country_tags` lists the source of each switch. A dead
        // country whose tag was taken then lists that tag, and after that
        // each slot it is moved out of, tags it never held. Some saves
        // repeat the source of the last switch, which is no new tag.
        let (count, last_from) = self
            .recorded()
            .fold((0, None), |(count, _), (_, from)| (count + 1, Some(from)));
        let previous = &self.country.previous_country_tags;
        previous
            .get(count..)
            .unwrap_or_default()
            .iter()
            .copied()
            .find(|&tag| Some(tag) != last_from)
            .unwrap_or(self.stored)
    }

    /// The switches in the country's history, in order. A switch never
    /// has the same source and destination.
    pub fn switches(&self) -> TagSwitches<'a> {
        let mut events = self.country.history.events.iter();
        let next = events.by_ref().find_map(tag_change);
        TagSwitches {
            events,
            next,
            latest: self.latest(),
        }
    }

    fn recorded(&self) -> impl Iterator<Item = (Eu4Date, CountryTag)> + 'a {
        self.country.history.events.iter().filter_map(tag_change)
    }
}

/// For an entry of `save.game.countries`:
/// `save.game.countries.iter().map(TagHistory::from)`.
impl<'a> From<&'a (CountryTag, Country)> for TagHistory<'a> {
    fn from((stored, country): &'a (CountryTag, Country)) -> Self {
        Self::new(*stored, country)
    }
}

fn tag_change((date, event): &(Eu4Date, CountryEvent)) -> Option<(Eu4Date, CountryTag)> {
    match *event {
        CountryEvent::ChangedTagFrom(from) => Some((*date, from)),
        _ => None,
    }
}

/// Iterator over a country's tag switches, from [`TagHistory::switches`].
#[derive(Debug, Clone)]
pub struct TagSwitches<'a> {
    events: std::slice::Iter<'a, (Eu4Date, CountryEvent)>,
    next: Option<(Eu4Date, CountryTag)>,
    latest: CountryTag,
}

impl Iterator for TagSwitches<'_> {
    type Item = TagSwitch;

    fn next(&mut self) -> Option<Self::Item> {
        loop {
            let (date, from) = self.next.take()?;
            self.next = self.events.by_ref().find_map(tag_change);
            let to = self.next.map_or(self.latest, |(_, tag)| tag);
            if from != to {
                return Some(TagSwitch { date, from, to });
            }
        }
    }
}

impl FusedIterator for TagSwitches<'_> {}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{models::CountryHistory, PdsDate};

    fn tag(tag: &str) -> CountryTag {
        tag.parse().unwrap()
    }

    fn country(froms: &[(i16, &str)], previous: &[&str], alive: bool) -> Country {
        let events = froms
            .iter()
            .map(|&(year, from)| {
                let date = Eu4Date::from_ymd(year, 1, 1);
                (date, CountryEvent::ChangedTagFrom(tag(from)))
            })
            .collect();
        Country {
            history: CountryHistory {
                events,
                ..Default::default()
            },
            previous_country_tags: previous.iter().map(|x| tag(x)).collect(),
            num_of_cities: i32::from(alive),
            ..Default::default()
        }
    }

    fn switches(history: TagHistory) -> Vec<(i16, String, String)> {
        history
            .switches()
            .map(|x| (x.date.year(), x.from.to_string(), x.to.to_string()))
            .collect()
    }

    #[test]
    fn a_chain_of_switches_ends_at_the_stored_tag() {
        let country = country(&[(1450, "SRH"), (1500, "DLH")], &["SRH", "DLH"], true);
        let history = TagHistory::new(tag("MUG"), &country);
        assert_eq!(history.initial(), tag("SRH"));
        assert_eq!(history.latest(), tag("MUG"));
        assert_eq!(
            switches(history),
            vec![
                (1450, "SRH".into(), "DLH".into()),
                (1500, "DLH".into(), "MUG".into())
            ]
        );
    }

    #[test]
    fn a_dead_country_whose_tag_was_taken_ends_at_that_tag() {
        // Sirhind formed Delhi and died. Jaunpur then formed Delhi, which
        // moved the old Delhi to the slot that Jaunpur left, and Bengal
        // formed Jaunpur, which moved it again.
        let country = country(&[(1449, "SRH")], &["SRH", "DLH", "JNP"], false);
        let history = TagHistory::new(tag("BNG"), &country);
        assert_eq!(history.latest(), tag("DLH"));
        assert_eq!(switches(history), vec![(1449, "SRH".into(), "DLH".into())]);
    }

    #[test]
    fn a_repeated_earlier_tag_is_not_a_switch() {
        // Some saves list a source twice in `previous_country_tags`.
        for alive in [true, false] {
            let country = country(&[(1520, "ENG")], &["ENG", "ENG"], alive);
            let history = TagHistory::new(tag("GBR"), &country);
            assert_eq!(switches(history), vec![(1520, "ENG".into(), "GBR".into())]);
        }
    }

    #[test]
    fn a_living_country_holds_its_stored_tag() {
        // Released into a slot that holds the dead Yemen.
        let country = country(&[], &["YEM"], true);
        let history = TagHistory::new(tag("ADE"), &country);
        assert_eq!(history.initial(), tag("YEM"));
        assert_eq!(history.latest(), tag("ADE"));
        assert_eq!(switches(history), vec![]);
    }
}

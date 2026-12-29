use super::{Color, SlotDatabase, StateId, id};
use crate::{
    Vic3Date, WholeNumber,
    stats::{Vic3CountryStatsIter, oldest_first},
    timeline::{Timeline, WEEKLY},
};
use arena_serde::{Arena, ArenaDeserialize};
use pdx_save::deserialize_pairs;
use serde::Deserializer;
use std::cmp::Reverse;

id!(
    /// Unlike its tag, this stays the same when a country forms another one, and
    /// no two countries of a save share it.
    CountryId
);

id!(
    /// The number of a culture in this save
    CultureId
);

#[derive(Debug, PartialEq, ArenaDeserialize)]
pub struct CountryManager<'bump> {
    pub database: SlotDatabase<'bump, CountryId, Country<'bump>>,
    /// The countries that the game files lack, such as a colonial
    /// administration, by tag (`D01`).
    #[arena(
        rename = "dynamic_country_definition_data",
        default,
        deserialize_with = "deserialize_pairs"
    )]
    pub dynamic_definitions: &'bump [(&'bump str, CountryDefinition)],
}

#[derive(Debug, Clone, Copy, PartialEq, ArenaDeserialize)]
pub struct CountryDefinition {
    pub color: Color,
}

#[derive(Debug, PartialEq, ArenaDeserialize)]
pub struct Country<'bump> {
    /// The tag. A revolt has the same tag as the country it rose against.
    pub definition: &'bump str,
    /// The country is annexed, or not yet formed. An annexed one can stay in the
    /// save for a year or more with its people, its series and its pacts, so
    /// leave it out of totals and ranks. [`Gamestate::country_rankings`] does not
    /// list it.
    ///
    /// [`Gamestate::country_rankings`]: super::Gamestate::country_rankings
    #[arena(default)]
    pub dead: bool,
    /// Earlier tags of the country. For many countries that never changed tag, it
    /// lists the present one, so leave out a tag equal to `definition`.
    #[arena(default)]
    pub previous_definitions: &'bump [&'bump str],
    /// A name that replaces the one of the tag.
    pub dynamic_name: Option<DynamicName<'bump>>,
    /// A color that replaces the one of the tag.
    pub map_color: Option<Color>,
    /// A country without land keeps an ID that no state has.
    pub capital: Option<StateId>,
    /// Pounds a year. In saves of version 1.1, what all buildings sold in a week.
    pub gdp: Series<'bump>,
    pub prestige: Series<'bump>,
    /// From 0 to 1, for the workforce of fully incorporated states. Empty in saves of
    /// older versions, such as 1.1.
    #[arena(default)]
    pub literacy: Series<'bump>,
    #[arena(rename = "avgsoltrend")]
    pub standard_of_living: Series<'bump>,
    pub pop_statistics: PopStatistics<'bump>,
}

#[derive(Debug, Clone, Copy, PartialEq, ArenaDeserialize)]
pub struct DynamicName<'bump> {
    /// A localization key.
    pub dynamic_country_name: Option<&'bump str>,
    /// A localization key.
    pub dynamic_country_adjective: Option<&'bump str>,
    /// The game writes the adjective of the overlord before the name, as in
    /// "French Senegal".
    #[arena(default)]
    pub use_overlord_prefix: bool,
}

impl CountryManager<'_> {
    /// The dates of the statistics of a country, for [`Series::iter_on`] and
    /// [`PopStatistics::records_on`].
    ///
    /// `None` for saves from before version 1.15, in which [`Series::iter`] has
    /// the right dates. Also for a country without GDP, and when no dates fit.
    pub fn timeline(&self, id: CountryId) -> Option<Timeline> {
        // Older versions sample the countries of the AI as often as those of
        // players.
        let is_slow = |x: &Country<'_>| x.gdp.sample_rate > WEEKLY;
        if !self.database.values().any(is_slow) {
            return None;
        }
        self.database.get(id)?.timeline(id)
    }
}

impl Country<'_> {
    fn timeline(&self, id: CountryId) -> Option<Timeline> {
        // All series that end on the same day share their dates, but some start
        // earlier.
        let (last, _) = self.gdp.last()?;
        let figures = [&self.gdp, &self.literacy, &self.standard_of_living];
        let mut figures: Vec<_> = figures
            .into_iter()
            .filter(|x| x.last().is_some_and(|(date, _)| date == last))
            .map(Series::values)
            .collect();
        figures.sort_by_key(|x| Reverse(x.len()));
        let prestige = self.prestige.values();
        let is_mean = |newer: usize| {
            let index = prestige.len().checked_sub(newer + 1);
            index.is_some_and(|x| prestige[x].fract() != 0.0)
        };
        Timeline::new(
            &figures,
            self.gdp.sample_rate,
            last,
            id.value() % 4,
            is_mean,
        )
    }
}

/// A statistic of a country over time, such as GDP.
///
/// In multiplayer, it can start decades after the country did, and on another
/// date than the other statistics of the country: GDP in 1861, for example, and
/// literacy in 1836.
#[derive(Debug, Default, PartialEq, ArenaDeserialize)]
pub struct Series<'bump> {
    sample_rate: i32,
    #[arena(default, deserialize_with = "deserialize_pairs")]
    channels: &'bump [(i32, Channel<'bump>)],
}

#[derive(Debug, PartialEq)]
struct Channel<'bump> {
    date: Vic3Date,
    /// Oldest first
    values: &'bump [f64],
}

impl<'bump> ArenaDeserialize<'bump> for Channel<'bump> {
    fn deserialize_in_arena<'de, D: Deserializer<'de>>(
        deserializer: D,
        arena: &'bump Arena,
    ) -> Result<Self, D::Error> {
        #[derive(ArenaDeserialize)]
        struct Ring<'bump> {
            date: Vic3Date,
            index: i32,
            values: &'bump [f64],
        }
        let ring = Ring::deserialize_in_arena(deserializer, arena)?;
        let mut values = ring.values;
        if ring.index > values.len() as i32 {
            let ordered = arena.alloc_slice_copy(values);
            oldest_first(ordered, ring.index);
            values = ordered;
        }
        Ok(Channel {
            date: ring.date,
            values,
        })
    }
}

impl Series<'_> {
    /// Dated samples, oldest first, as in
    /// [`Vic3CountryStats::iter`](crate::stats::Vic3CountryStats::iter). For the
    /// dates of a country that a player joined or left, use [`Series::iter_on`].
    ///
    /// Empty for a country that the game never measured: a decentralized one, or
    /// one that is only days old.
    pub fn iter(&self) -> Vic3CountryStatsIter<'_> {
        let channel = self.channels.iter().find(|(id, _)| *id == 0);
        Vic3CountryStatsIter::new(self.sample_rate, channel.map(|(_, x)| (x.date, x.values)))
    }

    /// The samples with the dates of `timeline`, oldest first. A series that ends
    /// on another day than GDP has the dates of [`Series::iter`].
    pub fn iter_on(&self, timeline: &Timeline) -> Vic3CountryStatsIter<'_> {
        match self.last() {
            Some((last, _)) if last == timeline.last() => {
                Vic3CountryStatsIter::on(timeline, self.values())
            }
            _ => self.iter(),
        }
    }

    fn values(&self) -> &[f64] {
        let channel = self.channels.iter().find(|(id, _)| *id == 0);
        channel.map_or(&[], |(_, x)| x.values)
    }

    /// The last sample. It can be weeks older than the save.
    pub(crate) fn last(&self) -> Option<(Vic3Date, f64)> {
        let (_, channel) = self.channels.iter().find(|(id, _)| *id == 0)?;
        Some((channel.date, *channel.values.last()?))
    }
}

/// The people of a country or a state. The save leaves out a number that is zero.
/// The aliases are the names in version 1.1.
#[derive(Debug, PartialEq, ArenaDeserialize)]
pub struct PopStatistics<'bump> {
    #[arena(default, alias = "lower_strata_pops")]
    population_lower_strata: WholeNumber,
    #[arena(default, alias = "middle_strata_pops")]
    population_middle_strata: WholeNumber,
    #[arena(default, alias = "upper_strata_pops")]
    population_upper_strata: WholeNumber,
    #[arena(default, alias = "radicals")]
    pub population_radicals: WholeNumber,
    /// The sum of the standard of living over all people, by culture. Empty in
    /// saves of older versions, such as 1.7.
    #[arena(default, deserialize_with = "deserialize_pairs")]
    standard_of_living_by_culture: &'bump [(CultureId, WholeNumber)],
    /// Only of a country.
    #[arena(alias = "population_trend")]
    trend_population: Option<Series<'bump>>,
}

impl PopStatistics<'_> {
    pub fn people(&self) -> i64 {
        let WholeNumber(lower) = self.population_lower_strata;
        let WholeNumber(middle) = self.population_middle_strata;
        let WholeNumber(upper) = self.population_upper_strata;
        lower + middle + upper
    }

    /// The people of a country on the dates that the game counted them, oldest
    /// first, as in [`Vic3PopulationStats::iter`](crate::stats::Vic3PopulationStats::iter).
    /// Decades can lie between two of them. For the dates of a country that a
    /// player joined or left, use [`PopStatistics::records_on`].
    pub fn records(&self) -> impl Iterator<Item = (Vic3Date, f64)> {
        let series = self.trend_population.iter();
        series.flat_map(|x| x.iter().changes())
    }

    /// As [`PopStatistics::records`], with the dates of `timeline`. Leaves out
    /// counts whose date is not known.
    pub fn records_on(&self, timeline: &Timeline) -> impl Iterator<Item = (Vic3Date, f64)> {
        let series = self.trend_population.iter();
        series.flat_map(|x| {
            let last = x.last().map_or(timeline.last(), |(date, _)| date);
            Vic3CountryStatsIter::counts(timeline, x.sample_rate, last, x.values()).changes()
        })
    }

    /// The mean over all people. `None` without people, and in saves of older
    /// versions, which do not record it.
    pub fn standard_of_living(&self) -> Option<f64> {
        let people = self.people();
        let by_culture = self.standard_of_living_by_culture;
        let sum: i64 = by_culture.iter().map(|(_, x)| x.0).sum();
        (people > 0 && !by_culture.is_empty()).then_some(sum as f64 / people as f64)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, ArenaDeserialize)]
pub struct CountryRanking {
    pub country: CountryId,
    pub rank: CountryRank,
    /// On the day of the save, unlike the last sample of [`Country::prestige`].
    pub prestige: f64,
    /// The position of the country, from 1. It sorts by rank first, so a major
    /// power can have more prestige than a great power above it.
    #[arena(rename = "score")]
    pub position: u32,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, ArenaDeserialize)]
#[arena(rename_all = "snake_case")]
pub enum CountryRank {
    GreatPower,
    MajorPower,
    MinorPower,
    InsignificantPower,
    UnrecognizedMajorPower,
    UnrecognizedRegionalPower,
    UnrecognizedPower,
    DecentralizedPower,
    #[arena(other)]
    Other,
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_full_series_starts_with_its_oldest_value() {
        // The game has written 5 values in a channel for 3
        let text = b"sample_rate=4 channels={ 0={ date=1836.1.5 index=5 values={ 4 5 3 } } }";
        let arena = Arena::new();
        let mut text =
            jomini::text::de::TextDeserializer::from_slice(text, jomini::Utf8Encoding::new());
        let series = Series::deserialize_in_arena(&mut text, &arena).unwrap();
        let day = |day| Vic3Date::from_ymdh(1836, 1, day, 0);
        assert!(
            series
                .iter()
                .eq([(day(3), 3.0), (day(4), 4.0), (day(5), 5.0)])
        );
    }
}

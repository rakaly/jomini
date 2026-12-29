use super::{Color, SlotDatabase, StateId, id};
use crate::{Vic3Date, WholeNumber, stats::Vic3CountryStatsIter, timeline::Timeline};
use arena_serde::ArenaDeserialize;
use pdx_save::deserialize_pairs;
use std::cmp::Reverse;

id!(
    /// Unlike its tag, this stays the same when a country forms another one, and
    /// no two countries of a save share it.
    CountryId
);

id!(
    /// The index of a culture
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

impl Country<'_> {
    /// When the figures of the country are from, in a save of several players. `None` for a country
    /// without figures, and when no dates fit them.
    pub fn timeline(&self, id: CountryId) -> Option<Timeline> {
        // The game reads them on the same day, but some can go back further.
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

/// A figure of a country over time.
///
/// In multiplayer, it can begin decades after the country did, and on another
/// date than the other figures of the country: GDP in 1861, for example, and
/// literacy in 1836.
#[derive(Debug, Default, PartialEq, ArenaDeserialize)]
pub struct Series<'bump> {
    sample_rate: i32,
    #[arena(default, deserialize_with = "deserialize_pairs")]
    channels: &'bump [(i32, Channel<'bump>)],
}

#[derive(Debug, PartialEq, ArenaDeserialize)]
struct Channel<'bump> {
    date: Vic3Date,
    values: &'bump [f64],
}

impl Series<'_> {
    /// Dated samples, oldest first, as in
    /// [`Vic3CountryStats::iter`](crate::stats::Vic3CountryStats::iter).
    ///
    /// Empty for a country that the game never measured: a decentralized one, or
    /// one that is only days old.
    pub fn iter(&self) -> Vic3CountryStatsIter<'_> {
        let channel = self.channels.iter().find(|(id, _)| *id == 0);
        Vic3CountryStatsIter::new(self.sample_rate, channel.map(|(_, x)| (x.date, x.values)))
    }

    /// Dated samples of a country in a save of several players, oldest first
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
    pub fn last(&self) -> Option<(Vic3Date, f64)> {
        let (_, channel) = self.channels.iter().find(|(id, _)| *id == 0)?;
        Some((channel.date, *channel.values.last()?))
    }
}

/// People of a country or a state. The game leaves out a figure that is zero.
/// The other names are of version 1.1.
#[derive(Debug, PartialEq, ArenaDeserialize)]
pub struct PopStatistics<'bump> {
    #[arena(default, alias = "lower_strata_pops")]
    pub population_lower_strata: WholeNumber,
    #[arena(default, alias = "middle_strata_pops")]
    pub population_middle_strata: WholeNumber,
    #[arena(default, alias = "upper_strata_pops")]
    pub population_upper_strata: WholeNumber,
    #[arena(default, alias = "radicals")]
    pub population_radicals: WholeNumber,
    /// The sum of the standard of living over all people, by culture. Empty in
    /// saves of older versions, such as 1.7.
    #[arena(default, deserialize_with = "deserialize_pairs")]
    pub standard_of_living_by_culture: &'bump [(CultureId, WholeNumber)],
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
    /// Decades can lie between two of them, and in multiplayer a date can be years
    /// off, see [`PopStatistics::records_on`].
    pub fn records(&self) -> impl Iterator<Item = (Vic3Date, f64)> {
        let series = self.trend_population.iter();
        series.flat_map(|x| x.iter().changes())
    }

    /// As [`PopStatistics::records`], for a country in a save of several players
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

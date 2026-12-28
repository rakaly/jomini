use crate::{PdsDate, Vic3Date};
use serde::Deserialize;
use std::collections::HashMap;
use std::collections::VecDeque;

#[derive(Debug, Deserialize, PartialEq)]
pub struct VicStatsChannel {
    /// Date of the last sample
    pub date: Vic3Date,
    /// Number of values written so far. Game version 1.1 has one less
    pub index: i32,
    /// Values, oldest first. Some only fill time, see [`Vic3CountryStats::iter`]
    pub values: Vec<f64>,
}
#[derive(Debug, Deserialize, PartialEq)]
pub struct Vic3CountryStats {
    /// Ticks that one value stands for. A day has 4 ticks
    pub sample_rate: i32,
    /// Capacity of a channel
    pub count: i32,
    /// Empty for a country that was never sampled
    #[serde(default)]
    pub channels: HashMap<i32, VicStatsChannel>,
}

/// The population of a country over time.
///
/// Unlike the other statistics, population can go unsampled for decades. See
/// [`Vic3PopulationStats::iter`].
#[derive(Debug, Deserialize, PartialEq)]
pub struct Vic3PopulationStats(pub Vic3CountryStats);

/// The dated samples of a [`Vic3CountryStats`], oldest first
#[derive(Debug)]
pub struct Vic3CountryStatsIter<'a> {
    last: Vic3Date,
    values: &'a [f64],
    // Days from a sample to the last one, and the index of its value
    samples: std::vec::IntoIter<(i32, usize)>,
}

impl<'a> Vic3CountryStatsIter<'a> {
    fn new(stats: &'a Vic3CountryStats) -> Self {
        let game_start = Vic3Date::from_ymdh(1836, 1, 1, 0);
        let (last, values): (_, &[f64]) = match stats.channels.get(&0) {
            Some(channel) => (channel.date, &channel.values),
            None => (game_start, &[]),
        };
        let updates = Updates {
            last,
            oldest: game_start.days_until(&last).max(0),
            days_per_value: (stats.sample_rate / 4).max(1),
        };
        let samples = if updates.days_per_value <= 7 {
            updates.frequent_samples(values)
        } else {
            updates.sparse_samples(values)
        };
        Vic3CountryStatsIter {
            last,
            values,
            samples: samples.into_iter(),
        }
    }
}

impl Vic3CountryStatsIter<'_> {
    /// Only the first value of each run of equal ones, without a zero: a country
    /// has none before its people are counted for the first time.
    pub(crate) fn changes(mut self) -> Self {
        let values = self.values;
        let mut samples: Vec<_> = self.samples.collect();
        samples.retain(|&(_, index)| {
            values[index] != 0.0 && (index == 0 || values[index] != values[index - 1])
        });
        self.samples = samples.into_iter();
        self
    }
}

impl Iterator for Vic3CountryStatsIter<'_> {
    type Item = (Vic3Date, f64);
    fn next(&mut self) -> Option<Self::Item> {
        let (age, index) = self.samples.next()?;
        Some((self.last.add_days(-age), self.values[index]))
    }
}

/// The game keeps the mean of four weekly values when a country stops being played
const DAYS_PER_PLAYED_VALUE: i32 = 28;

/// The longest time between two samples without a gap: two updates of 28 and 35
/// days, when the first is too soon for the 30 days of a value in 1.15
const MAX_SAMPLE_DAYS: i32 = 63;

/// The days on which the game updates a country: once a month, always on the
/// same day of the week and in the same week of the month.
///
/// Days are counted back from the last sample, as an age. All updates are a
/// multiple of 7 days old.
#[derive(Debug)]
struct Updates {
    last: Vic3Date,
    // Age of the start of the game
    oldest: i32,
    days_per_value: i32,
}

impl Updates {
    fn contains(&self, age: i32) -> bool {
        let week = |date: Vic3Date| (date.day() - 1) / 7;
        week(self.last.add_days(-age)) == week(self.last)
    }

    /// The age and index of each sample when every week has a value.
    fn frequent_samples(&self, values: &[f64]) -> Vec<(i32, usize)> {
        let newest = values.len().saturating_sub(1);
        // A change of rate can leave a few values too many for the time since
        // the start of the game. Spread them over that time.
        let days = (newest as i32 * self.days_per_value).min(self.oldest);
        let age = |index: usize| match index {
            0 => self.snap_to_start(days),
            _ => (i64::from(days) * (newest - index) as i64 / newest as i64) as i32,
        };
        let changes = |index: usize| values[index] != values[index - 1];

        // The updates show a sample that repeats the value before it, but the
        // game samples the countries of players every week. There, and in
        // daily values, only a change of value shows a sample. A value that
        // stays the same for longer than the time between samples was sampled
        // again, or it would look like a gap.
        let monthly = self.days_per_value == 7
            && (1..values.len()).all(|x| !changes(x) || self.contains(age(x)));
        let mut previous = days;
        (0..values.len())
            .map(|index| (age(index), index))
            .filter(|&(age, index)| {
                let sampled = match index {
                    0 => true,
                    _ if monthly => self.contains(age),
                    _ => changes(index) || previous - age > MAX_SAMPLE_DAYS - self.days_per_value,
                };
                let kept = index == newest || (age > 0 && sampled);
                if kept {
                    previous = age;
                }
                kept
            })
            .collect()
    }

    /// The age and index of each sample when a value stands for more than a
    /// week.
    ///
    /// The save dates the last value only, so this looks for the day from
    /// which the updates would have written this many values.
    fn sparse_samples(&self, values: &[f64]) -> Vec<(i32, usize)> {
        let Some(newest) = values.len().checked_sub(1) else {
            return Vec::new();
        };

        // Each entry is an update, the number of values newer than it, and the
        // entry of the sample that follows it.
        let mut updates = vec![(0, 0, 0)];
        for age in (7..=self.oldest).step_by(7).filter(|&x| self.contains(x)) {
            let age = self.snap_to_start(age);
            let next = updates
                .iter()
                .rposition(|(next, ..)| age - next >= self.days_per_value);
            if let Some(next) = next {
                let (next_age, newer, _) = updates[next];
                let newer = newer + ((age - next_age) / self.days_per_value) as usize;
                updates.push((age, newer, next));
            }
        }

        // More values than the updates allow: a player had the country, and the
        // oldest values are 28 days apart. Find where the two parts meet.
        let mut samples = Vec::new();
        let mut entry = updates
            .iter()
            .rposition(|&(_, newer, _)| newer <= newest)
            .unwrap_or(0);
        if entry == updates.len() - 1 && updates[entry].1 < newest {
            entry = updates
                .iter()
                .rposition(|(age, newer, _)| {
                    (newest - newer) as i32 * DAYS_PER_PLAYED_VALUE <= self.oldest - age
                })
                .unwrap_or(0);
            let (age, newer, _) = updates[entry];
            let played = (newest - newer) as i32;
            let days = self.oldest - age;
            samples.extend((0..played).map(|x| (self.oldest - days * x / played, x as usize)));
        }

        while entry != 0 {
            let (age, newer, next) = updates[entry];
            let index = newest - newer;
            let next_index = newest - updates[next].1;
            samples.push((age, index));
            // Fill repeats the old value, so a change is a sample of its own
            samples.extend(
                (index + 1..next_index)
                    .filter(|&x| values[x] != values[x - 1])
                    .map(|x| (age - (x - index) as i32 * self.days_per_value, x)),
            );
            entry = next;
        }
        samples.push((0, newest));
        samples
    }

    /// A country with an update in the first week has its first sample on the
    /// day the game starts. The days this adds must not amount to a value.
    fn snap_to_start(&self, age: i32) -> i32 {
        if age > 0 && self.oldest - age < self.days_per_value.min(7) {
            self.oldest
        } else {
            age
        }
    }
}

#[derive(Debug)]
pub struct Vic3CountryStatsAllignedIter<T1, T2> {
    a: T1,
    b: T2,
}

impl<A, B, T1, T2> Iterator for Vic3CountryStatsAllignedIter<T1, T2>
where
    T1: Iterator<Item = (Vic3Date, A)>,
    T2: Iterator<Item = (Vic3Date, B)>,
{
    type Item = (Vic3Date, (A, B));
    fn next(&mut self) -> Option<Self::Item> {
        let mut a = self.a.next()?;
        let mut b = self.b.next()?;
        loop {
            if a.0 < b.0 {
                while a.0 < b.0 {
                    a = self.a.next()?;
                }
            } else {
                while b.0 < a.0 {
                    b = self.b.next()?;
                }
            }
            // The one that catches up can jump a gap, and is then ahead
            if a.0.days_until(&b.0).abs() <= MAX_SAMPLE_DAYS {
                return Some((a.0.max(b.0), (a.1, b.1)));
            }
        }
    }
}
/*
The idea of the code bellow is to flatten a tuple of structure
T1: E
T1: (T1, E)

Into array [E;N] for arbitrary N
*/
#[derive(Debug)]
pub struct One;

#[derive(Debug)]
pub struct Succ<T>(std::marker::PhantomData<T>);

pub trait Value {
    const N: usize;
}

impl Value for One {
    const N: usize = 1;
}

impl<T> Value for Succ<T>
where
    T: Value,
{
    const N: usize = 1 + T::N;
}

// N is the size of the output
// Idx keeps track at which position each recursion needs to insert
pub trait FlattenedTuple<const N: usize, Idx, Elem: std::marker::Copy>
where
    Idx: Value,
{
    fn flattened(self) -> [Elem; N];
}

impl<const N: usize, Elem: std::marker::Copy> FlattenedTuple<N, One, Elem> for Elem {
    fn flattened(self) -> [Elem; N] {
        let arr: [Elem; N] = [self; N];
        arr
    }
}

impl<const N: usize, T, Idx, Elem: std::marker::Copy> FlattenedTuple<N, Succ<Idx>, Elem>
    for (T, Elem)
where
    T: FlattenedTuple<N, Idx, Elem>,
    Idx: Value,
{
    fn flattened(self) -> [Elem; N] {
        let (rest, z) = self;
        let mut rec_arr = rest.flattened();
        rec_arr[Idx::N] = z;
        rec_arr
    }
}

fn flattened_iter<const N: usize, T, Idx, Itm>(
    iter: T,
) -> impl Iterator<Item = (Vic3Date, [f64; N])>
where
    T: Iterator<Item = (Vic3Date, Itm)>,
    Itm: FlattenedTuple<N, Idx, f64>,
    Idx: Value,
{
    // This should be encoded into the type system, but it's not for some
    // reason.
    assert!(
        Idx::N == N,
        "flattened_iter called with wrong types. Are you destructuring the right amount of elements?"
    );
    iter.map(|(date, s)| (date, s.flattened()))
}
/* ======= */

/// Growth over the last year, from the average of its first quarter to the
/// average of its last. It has no item without a sample from about a year before:
/// in the first year, and after a gap.
#[derive(Debug)]
pub struct Vic3StatsGDPIter<T> {
    gdp_stats: T,
    last_year: VecDeque<(Vic3Date, f64)>,
}

impl<T> Vic3StatsGDPIter<T> {
    pub fn new(gdp_stats: T) -> Vic3StatsGDPIter<T> {
        Vic3StatsGDPIter {
            gdp_stats,
            last_year: VecDeque::with_capacity(366),
        }
    }
}

impl<T1> Iterator for Vic3StatsGDPIter<T1>
where
    T1: Iterator<Item = (Vic3Date, f64)>,
{
    type Item = T1::Item;
    fn next(&mut self) -> Option<Self::Item> {
        // Vaguely based off https://www.investopedia.com/terms/r/realeconomicrate.asp
        loop {
            let (new_date, new_gdp) = self.gdp_stats.next()?;
            self.last_year.push_back((new_date, new_gdp));

            // Samples are unevenly spaced, so drop only what the year can spare
            while let Some((date, _)) = self.last_year.get(1)
                && date.days_until(&new_date) >= 365
            {
                self.last_year.pop_front();
            }
            let (old_date, _old_gdp) = *self.last_year.front()?;
            let days = old_date.days_until(&new_date);
            if !(365..=365 + MAX_SAMPLE_DAYS).contains(&days) {
                continue;
            }

            let q1_idx = self
                .last_year
                .partition_point(|(date, _)| old_date.days_until(date) < 90);
            let q3_idx = self
                .last_year
                .partition_point(|(date, _)| old_date.days_until(date) < 270);
            let q1 = self.last_year.iter().take(q1_idx);
            let q4 = self.last_year.iter().skip(q3_idx);
            let q1_avg_gdp: f64 = q1.map(|(_, g)| g).sum::<f64>() / q1_idx as f64;
            let q4_avg_gdp: f64 =
                q4.map(|(_, g)| g).sum::<f64>() / ((self.last_year.len() - q3_idx) as f64);
            return Some((new_date, q4_avg_gdp / q1_avg_gdp - 1.0));
        }
    }
}

/// Growth from one sample to the first that is at least `days_back` days later.
///
/// Another way to compute growth, but more jumpy. It has no item for a growth
/// across a gap in the samples, and starts again after it.
#[derive(Debug)]
pub struct Vic3CountryStatsRateIter<T> {
    stats: T,
    days_back: i32,
    prev: Option<(Vic3Date, f64)>,
}

impl<T> Vic3CountryStatsRateIter<T> {
    pub fn new(stats: T, days_back: i32) -> Vic3CountryStatsRateIter<T> {
        Vic3CountryStatsRateIter {
            stats,
            days_back,
            prev: None,
        }
    }
}

impl<T1> Iterator for Vic3CountryStatsRateIter<T1>
where
    T1: Iterator<Item = (Vic3Date, f64)>,
{
    type Item = T1::Item;
    fn next(&mut self) -> Option<Self::Item> {
        loop {
            let (curr_date, x) = self.stats.next()?;
            let (prev_date, prev_x) = *self.prev.get_or_insert((curr_date, x));
            let days = prev_date.days_until(&curr_date);
            if days < self.days_back {
                continue;
            }
            self.prev = Some((curr_date, x));
            if days <= self.days_back + MAX_SAMPLE_DAYS {
                return Some((curr_date, (x - prev_x) / prev_x));
            }
        }
    }
}

impl Vic3CountryStatsIter<'_> {
    pub fn zip_aligned<T, T1>(self, other: T1) -> Vic3CountryStatsAllignedIter<Self, T1>
    where
        T1: Iterator<Item = (Vic3Date, T)>,
    {
        Vic3CountryStatsAllignedIter { a: self, b: other }
    }
}

impl<A: Iterator, B: Iterator> Vic3CountryStatsAllignedIter<A, B> {
    pub fn zip_aligned<T, T1>(self, other: T1) -> Vic3CountryStatsAllignedIter<Self, T1>
    where
        T1: Iterator<Item = (Vic3Date, T)>,
    {
        Vic3CountryStatsAllignedIter { a: self, b: other }
    }
    pub fn flat<const N: usize, Idx, Itm>(self) -> impl Iterator<Item = (Vic3Date, [f64; N])>
    where
        Self: Iterator<Item = (Vic3Date, Itm)>,
        Itm: FlattenedTuple<N, Idx, f64>,
        Idx: Value,
    {
        flattened_iter(self)
    }
}

impl Vic3CountryStats {
    /// Dated samples, oldest first.
    ///
    /// The game writes one value for each `sample_rate` of time that has passed
    /// since the last sample. Only the newest is a measurement, and the others
    /// repeat the old value. This leaves the repeats out. In the weekly and daily
    /// values of a player's country, a sample equal to the one before it looks
    /// like a repeat, so it is left out too, except at the end and once in 63 days.
    ///
    /// The last date is exact. In 1.15, the game rewrites a series when a country
    /// starts or stops being played: it writes each value four times, or keeps the
    /// mean of four. The save does not record when, so the older dates of such a
    /// country are estimates, which can be years off.
    ///
    /// In multiplayer, the game can also drop the older values, so the first
    /// sample can be decades later than the start of the country.
    pub fn iter(&self) -> Vic3CountryStatsIter<'_> {
        Vic3CountryStatsIter::new(self)
    }
    pub fn growth_rate(
        &self,
        days_back: i32,
    ) -> Vic3CountryStatsRateIter<Vic3CountryStatsIter<'_>> {
        Vic3CountryStatsRateIter {
            stats: self.iter(),
            days_back,
            prev: None,
        }
    }

    pub fn gdp_growth(&self) -> Vic3StatsGDPIter<Vic3CountryStatsIter<'_>> {
        Vic3StatsGDPIter::new(self.iter())
    }
}

impl Vic3PopulationStats {
    /// The dated records, oldest first: the first value, and each one that differs
    /// from the value before it.
    ///
    /// The game writes values all the time but counts the people only now and then,
    /// at times decades apart, and repeats the last count in between. So a repeat
    /// says nothing of its date, and that holds for the last value too. It can
    /// differ by tens of percents from the people of the save's own date.
    ///
    /// Dates are as in [`Vic3CountryStats::iter`], but the older ones can be a
    /// week off for any country, and years off in multiplayer.
    pub fn iter(&self) -> Vic3CountryStatsIter<'_> {
        self.0.iter().changes()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use jomini::text::de::from_utf8_slice;
    use serde::Deserialize;

    #[derive(Debug, Deserialize, PartialEq)]
    struct TestCountryForStats {
        gdp: Vic3CountryStats,
    }
    const TEST_STATS: &[u8] = br#"gdp={
				sample_rate=28
				count=4
				channels={
					0={
						date=1836.1.28
						index=4
						values={
							1194501.51448 1194520.51448 1194300.51448 
						}
					}
				}
}"#;

    /// The dates of a series whose values count up, with `written` values for
    /// each sample.
    fn sample_dates(sample_rate: i32, last: &str, written: &[usize]) -> Vec<String> {
        let mut values = Vec::new();
        for (sample, count) in written.iter().enumerate() {
            values.extend(std::iter::repeat_n(
                sample.saturating_sub(1) as f64,
                count - 1,
            ));
            values.push(sample as f64);
        }
        let channel = VicStatsChannel {
            date: Vic3Date::parse(last).unwrap(),
            index: values.len() as i32,
            values,
        };
        let stats = Vic3CountryStats {
            sample_rate,
            count: 5214,
            channels: HashMap::from([(0, channel)]),
        };
        let (dates, values): (Vec<_>, Vec<_>) = stats.iter().unzip();
        assert!(
            values
                .iter()
                .copied()
                .eq((0..written.len()).map(|x| x as f64))
        );
        dates.iter().map(|x| x.game_fmt().to_string()).collect()
    }

    #[test]
    fn test_sample_dates() {
        // Britain in 1.15
        assert_eq!(
            sample_dates(120, "1836.7.14", &[1, 1, 1, 1, 1]),
            [
                "1836.1.13",
                "1836.3.10",
                "1836.4.14",
                "1836.6.9",
                "1836.7.14"
            ]
        );
        // A country with updates in the first week of the month
        assert_eq!(
            sample_dates(120, "1836.6.2", &[1, 1, 2, 1]),
            ["1836.1.1", "1836.2.3", "1836.4.7", "1836.6.2"]
        );
        // Britain in 1.14
        assert_eq!(
            sample_dates(28, "1836.4.14", &[1, 4, 4, 5]),
            ["1836.1.13", "1836.2.10", "1836.3.10", "1836.4.14"]
        );
        // The country of a player in 1.15, played since February. The older
        // values are 28 days apart, on another week than the last sample.
        assert_eq!(
            sample_dates(28, "1836.3.12", &[1, 4, 4, 1, 1]),
            [
                "1836.1.1",
                "1836.1.29",
                "1836.2.26",
                "1836.3.5",
                "1836.3.12"
            ]
        );
        // A country that a player had until now
        assert_eq!(
            sample_dates(120, "1836.5.21", &[1, 1, 1, 1, 1, 1]),
            [
                "1836.1.1",
                "1836.1.29",
                "1836.2.26",
                "1836.3.26",
                "1836.4.23",
                "1836.5.21"
            ]
        );
        // A country that a player had until 1836.4.23. The save does not say
        // when, so the last date before the change is an estimate.
        assert_eq!(
            sample_dates(120, "1836.10.22", &[1, 1, 1, 1, 1, 1, 1, 1, 1]),
            [
                "1836.1.1",
                "1836.1.29",
                "1836.2.26",
                "1836.3.26",
                "1836.4.25",
                "1836.5.28",
                "1836.7.23",
                "1836.8.27",
                "1836.10.22"
            ]
        );
        // The population of a country in a 1.15 multiplayer game, one value a day
        assert_eq!(
            sample_dates(4, "1836.2.8", &[1, 7, 3, 7, 7, 7]),
            [
                "1836.1.8",
                "1836.1.15",
                "1836.1.18",
                "1836.1.25",
                "1836.2.1",
                "1836.2.8"
            ]
        );
    }

    #[test]
    fn test_population_gap() {
        // The Netherlands in 1.15, not sampled for 35 years. Its save from 1870
        // holds the first value only. The last values repeat the sample of
        // September, and are none of October.
        let mut values = vec![2772765.0; 1860];
        values.extend([4550734.0; 5]);
        let channel = VicStatsChannel {
            date: Vic3Date::from_ymdh(1871, 10, 1, 0),
            index: 1865,
            values,
        };
        let stats = Vic3PopulationStats(Vic3CountryStats {
            sample_rate: 28,
            count: 5214,
            channels: HashMap::from([(0, channel)]),
        });
        let samples: Vec<_> = stats.iter().collect();
        assert_eq!(
            samples,
            [
                (Vic3Date::from_ymdh(1836, 1, 1, 0), 2772765.0),
                (Vic3Date::from_ymdh(1871, 9, 3, 0), 4550734.0),
            ]
        );
        assert_eq!(Vic3CountryStatsRateIter::new(stats.iter(), 365).count(), 0);

        // The same in the weekly values of a player's country is not a gap
        let mut prestige = stats.0;
        prestige.channels.get_mut(&0).unwrap().values[..2].copy_from_slice(&[1.0, 2.0]);
        assert_eq!(prestige.growth_rate(365).count(), 34);
    }

    #[test]
    fn test_stats_align_multiple_sample_rate() {
        let date = Vic3Date::from_ymdh(1836, 1, 1, 0);
        let stats_a: Vec<(Vic3Date, i32)> = vec![
            (date.add_days(0), 1),
            (date.add_days(2), 1),
            (date.add_days(4), 1),
            (date.add_days(6), 1),
            (date.add_days(8), 1),
            (date.add_days(10), 1),
            (date.add_days(12), 1),
        ];
        let stats_b: Vec<(Vic3Date, i32)> = vec![
            (date.add_days(0), 1),
            (date.add_days(4), 1),
            (date.add_days(8), 1),
        ];

        let zip_a_b = Vic3CountryStatsAllignedIter {
            a: stats_a.iter().copied(),
            b: stats_b.iter().copied(),
        };
        let zip_b_a = Vic3CountryStatsAllignedIter {
            b: stats_a.iter().copied(),
            a: stats_b.iter().copied(),
        };
        let zipped_a_b: Vec<_> = zip_a_b.collect();
        let zipped_b_a: Vec<_> = zip_b_a.collect();
        assert_eq!(3, zipped_a_b.len());
        assert_eq!(zipped_b_a.len(), zipped_a_b.len());
    }

    #[test]
    fn test_stats_align_non_multiple_sample_rate() {
        let date = Vic3Date::from_ymdh(1836, 1, 1, 0);
        let stats_a: Vec<(Vic3Date, i32)> = vec![
            (date.add_days(0), 1),
            (date.add_days(2), 1),
            (date.add_days(4), 1),
            (date.add_days(6), 1),
            (date.add_days(8), 1),
            (date.add_days(10), 1),
            (date.add_days(12), 1),
        ];
        let stats_b: Vec<(Vic3Date, i32)> = vec![
            (date.add_days(0), 1),
            (date.add_days(3), 1),
            (date.add_days(6), 1),
            (date.add_days(9), 1),
            (date.add_days(12), 1),
        ];

        let zip_a_b = Vic3CountryStatsAllignedIter {
            a: stats_a.iter().copied(),
            b: stats_b.iter().copied(),
        };
        let zip_b_a = Vic3CountryStatsAllignedIter {
            b: stats_a.iter().copied(),
            a: stats_b.iter().copied(),
        };
        let zipped_a_b: Vec<_> = zip_a_b.collect();
        let zipped_b_a: Vec<_> = zip_b_a.collect();
        println!("Into iter {:?}", zipped_a_b);
        assert_eq!(5, zipped_a_b.len());
        assert_eq!(zipped_b_a.len(), zipped_a_b.len());
    }

    #[test]
    fn test_stats_align_same_len() {
        let stats_a: TestCountryForStats = from_utf8_slice(TEST_STATS).expect("test");
        let stats_b: TestCountryForStats = from_utf8_slice(TEST_STATS).expect("test");
        let zip = stats_b.gdp.iter().zip_aligned(stats_a.gdp.iter());
        let zipped: Vec<_> = zip.collect();
        println!("Into iter {:?}", zipped);
        assert_eq!(3, zipped.len());
    }

    #[test]
    fn test_flatten() {
        let date = Vic3Date::from_ymdh(1836, 1, 1, 0);
        let t1: ((f64, f64), f64) = ((1.0, 2.0), 3.0);
        let [x, y, z]: [f64; 3] = t1.flattened();
        assert_eq!(x, 1.0);
        assert_eq!(y, 2.0);
        assert_eq!(z, 3.0);
        let t1_vec = [(date, t1), (date, t1), (date, t1)];
        let t1_flat: Vec<f64> = flattened_iter(t1_vec.iter().copied())
            .map(|(_, [_, y, _])| y)
            .collect();
        assert_eq!(vec![2.0, 2.0, 2.0], t1_flat);
        let t2: (_, f64) = (t1, 0.0);
        let [_, _y, _z, x]: [f64; 4] = t2.flattened();
        assert_eq!(x, 0.0);
        let t2_vec = [(date, t2), (date, t2), (date, t2)];
        let t2_flat: Vec<f64> = flattened_iter(t2_vec.iter().copied())
            .map(|(_, [_, _, y, _])| y)
            .collect();
        assert_eq!(vec![3.0, 3.0, 3.0], t2_flat);

        let t3: (_, f64) = (t2, 0.0);
        let t3_vec = [(date, t3), (date, t3), (date, t3)];
        assert_eq!(x, 0.0);
        let t3_flat: Vec<f64> = flattened_iter(t3_vec.iter().copied())
            .map(|(_, [_, _, y, _, _])| y)
            .collect();
        assert_eq!(vec![3.0, 3.0, 3.0], t3_flat);
    }
    #[test]
    fn test_growth_rate() {
        let date = Vic3Date::from_ymdh(1836, 1, 1, 0);
        let stats: Vec<(Vic3Date, f64)> = vec![
            (date.add_days(0), 1.0),
            (date.add_days(365), 1.2),
            (date.add_days(730), 1.44),
            (date.add_days(1095), 2.0736),
            (date.add_days(1460), 4.1472),
        ];
        let rate_iter = Vic3CountryStatsRateIter {
            stats: stats.iter().copied(),
            days_back: 365,
            prev: None,
        };
        let (_, rate): (Vec<_>, Vec<_>) = rate_iter.unzip();
        assert_eq!(vec![0.19999999999999996, 0.2, 0.44, 1.0], rate);
    }

    #[test]
    fn test_gap() {
        let date = Vic3Date::from_ymdh(1836, 1, 1, 0);
        let stats = [(0, 1.0), (365, 1.5), (7300, 6.0), (7665, 9.0)]
            .map(|(days, x)| (date.add_days(days), x));
        let rates: Vec<_> = Vic3CountryStatsRateIter::new(stats.into_iter(), 365).collect();
        assert_eq!(rates, [(stats[1].0, 0.5), (stats[3].0, 0.5)]);
        let growth = Vic3StatsGDPIter::new(stats.into_iter()).map(|(_, x)| x);
        assert_eq!(growth.collect::<Vec<_>>(), [0.5, 0.5]);

        // A gap must not pair a sample with one from before it
        let monthly = || (0..300).map(|x| (date.add_days(x * 28), x));
        let sparse = [0, 7, 7300].map(|days| (date.add_days(days), days));
        let pairs = Vic3CountryStatsAllignedIter {
            a: sparse.into_iter(),
            b: monthly(),
        };
        let pairs: Vec<_> = pairs.map(|(_, pair)| pair).collect();
        assert_eq!(pairs, [(0, 0), (7300, 261)]);

        // Nor the last sample with one from long after it
        let pairs = Vic3CountryStatsAllignedIter {
            a: sparse[..2].iter().copied(),
            b: monthly().skip(1),
        };
        assert_eq!(pairs.count(), 0);
    }

    #[test]
    fn test_gdp_growth_rate() {
        let date = Vic3Date::from_ymdh(1836, 1, 1, 0);
        let stats: Vec<(Vic3Date, f64)> = vec![
            (date.add_days(0), 1.0),
            (date.add_days(90), 1.0),
            (date.add_days(180), 1.1),
            (date.add_days(270), 1.4),
            (date.add_days(365), 1.4),
            (date.add_days(455), 1.4),
            (date.add_days(545), 1.4),
            // Less than a year after the sample at 270
            (date.add_days(600), 1.4),
        ];
        let rate_iter = Vic3StatsGDPIter::new(stats.iter().copied());
        let (_, rate): (Vec<_>, Vec<_>) = rate_iter.unzip();
        assert_eq!(
            vec![
                0.3999999999999999,
                0.3999999999999999,
                0.2727272727272725,
                0.27272727272727226
            ],
            rate
        );
    }

    use std::iter::{repeat, successors};
    #[test]
    fn test_exp_growth_rate() {
        let date = Vic3Date::from_ymdh(1836, 1, 1, 0);
        let ex = || successors(Some(1.0), |n| Some(n + 1.0)).map(|n: f64| n.exp());
        const N: usize = 20;
        let days = |add| successors(Some(date), move |d| Some((*d).add_days(add)));
        let exp_stats = days(365).take(N).zip(ex());
        let rate_iter = Vic3CountryStatsRateIter {
            stats: exp_stats,
            days_back: 365,
            prev: None,
        };
        let diff = rate_iter
            .map(|(_date, rate)| rate)
            .zip(repeat(std::f64::consts::E).map(|n| n - 1.0))
            .map(|(l, r)| (l - r).abs())
            .filter(|n| n < &0.00001);
        assert_eq!(N - 1, diff.count());
    }
}

//! Works out the dates of a country's statistics, such as GDP, after a change of control.
//!
//! # The problem
//!
//! The save stores a statistic as a list of values, the date of the last value, and one sample
//! rate. Counting back from the last date works only if the rate never changed. But the rate depends
//! on who controls the country:
//!
//! | Controlled by | The game adds a value                     |
//! |---------------|-------------------------------------------|
//! | A player      | every week                                |
//! | The AI        | every 5 to 9 weeks, 6 weeks on average    |
//!
//! When control changes, the game converts the whole list to the new rate, by count and not by
//! date:
//!
//! - A player joins: every value is repeated four times. `[10, 20]` becomes
//!   `[10, 10, 10, 10, 20, 20, 20, 20]`.
//! - A player leaves: every four values become their mean. `[10, 11, 12, 13]` becomes `[11.5]`.
//!
//! So a value can stand for four weeks or for six, and nothing in the save tells which. Over a long
//! game, the difference adds up to years. The save does not record when control changed.
//!
//! Saves from before version 1.15 do not have this problem. They use one rate for all countries.
//!
//! # The clues
//!
//! - **Groups of four equal values** are from before the last player joined. The weekly values
//!   after them count back to the day that player joined.
//! - **A value that repeats the one before it** marks a gap of about two months between AI samples,
//!   which the game fills with the old value. The calendar says when such gaps occur.
//! - **Prestige with a fraction** is a mean, so a player controlled the country then. Prestige is
//!   otherwise a whole number.
//!
//! # The solution
//!
//! `Timeline::new` tries the possible dates of each value, from the oldest to the newest. Each
//! unlikely event, such as a change of control, has a cost, and the dates with the lowest total cost
//! win. A date can be some weeks off.

use crate::{PdsDate, Vic3Date};

/// The `sample_rate` of a country that a player controls, a week in ticks
pub(crate) const WEEKLY: i32 = 28;
const WEEKS_PER_MEAN: usize = 4;

// What each unlikely event costs in the search

/// A player joins or leaves
const CHANGE: u16 = 10;
/// The first value is from later than the start of the game
const LATE: u16 = 30;
/// A value repeats without a gap to fill, which happens in small countries where little changes
const SAME: u16 = 12;
/// The calendar has a gap, but the old value is not repeated to fill it
const NOT_FILLED: u16 = 30;

/// The longest time between two samples
const MAX_SAMPLE_DAYS: i32 = 63;

/// A country that exists from the start has its first value within this many days
const OPENING_DAYS: i32 = 42;

/// The dates of the GDP, literacy, standard of living and prestige of one country
#[derive(Debug)]
pub struct Timeline {
    /// The date of the last value
    last: Vic3Date,
    /// For each dated value, newest first: its age in days, counted from `last`, and how many values
    /// follow it
    samples: Vec<(i32, usize)>,
    /// Periods in which the AI had the country, oldest first, as the ages in days of the first and
    /// the last sample
    unplayed: Vec<(i32, i32)>,
}

/// How the game made a value
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Kind {
    /// Read on one day, while the AI had the country
    Sample,
    /// The mean of four weekly values of a player
    Mean,
}

/// A possible date of a value: its index, how it was made, and its age in weeks
type Step = (usize, Kind, usize);

struct Search<'a> {
    /// Whether a value is the same as the one before it
    repeats: &'a [bool],
    /// Whether prestige shows that the value at an index is a mean
    is_mean: &'a dyn Fn(usize) -> bool,
    /// By age in weeks: whether the game samples AI countries in that week
    reads: Vec<bool>,
}

impl Search<'_> {
    /// Calls `visit` with each possible date of the value before this one, and its cost
    fn before(&self, (index, kind, week): Step, mut visit: impl FnMut(Step, u16)) {
        if index == 0 {
            return;
        }
        let repeat = if self.repeats[index] { SAME } else { 0 };
        let mut go = |values: usize, kind: Kind, weeks: usize, cost: u16| {
            let Some(before) = index.checked_sub(values) else {
                return;
            };
            let week = week + weeks;
            let is_possible = match kind {
                Kind::Sample => !(self.is_mean)(before) && self.reads.get(week) == Some(&true),
                Kind::Mean => week < self.reads.len(),
            };
            if is_possible {
                visit((before, kind, week), cost + repeat);
            }
        };
        match kind {
            Kind::Mean => {
                go(1, Kind::Mean, WEEKS_PER_MEAN, 0);
                for weeks in 4..=7 {
                    go(1, Kind::Sample, weeks, CHANGE);
                }
            }
            Kind::Sample => {
                // The game writes a value for each 30 days, and all but the last are the old one.
                let values = |weeks: usize| (weeks * 7 / 30).max(1);
                let cost = |weeks: usize| {
                    let mut fill = (index + 1).saturating_sub(values(weeks))..index;
                    if fill.all(|x| self.repeats[x]) {
                        0
                    } else {
                        NOT_FILLED
                    }
                };
                let mut reads = (1..=13).filter(|x| self.reads.get(week + x) == Some(&true));
                if let Some(first) = reads.next() {
                    if first * 7 >= 30 {
                        go(values(first), Kind::Sample, first, cost(first));
                    }
                    // The game skips a sample that comes less than 30 days after the last one.
                    if let Some(second) = reads.next()
                        && (second - first) * 7 < 30
                    {
                        go(values(second), Kind::Sample, second, cost(second));
                    }
                }
                for weeks in 1..=13 {
                    go(values(weeks), Kind::Mean, weeks, CHANGE + cost(weeks));
                }
            }
        }
    }

    /// The dates of a country that no player ever had, newest first. `None` if a player had it.
    fn only_samples(&self, newest: Step) -> Option<Vec<Step>> {
        let mut steps = vec![newest];
        loop {
            let step = *steps.last()?;
            if step.0 == 0 {
                return Some(steps);
            }
            let mut before = None;
            self.before(step, |x, cost| {
                if x.1 == Kind::Sample && cost < NOT_FILLED {
                    before = Some(x);
                }
            });
            steps.push(before?);
        }
    }

    /// The dates with the lowest total cost, newest first. `ends` has the possible dates of the
    /// newest value and what each costs, and `start` is the age of the start of the game in weeks.
    fn cheapest(&self, ends: &[(Step, u16)], start: usize) -> Option<Vec<Step>> {
        let (values, weeks) = (self.repeats.len(), self.reads.len());
        let mut costs = Costs::new(values, weeks);
        for index in 0..values {
            // A value stands for two weeks or more on average, however often control changes.
            let reachable = 2 * (values - 1 - index)..weeks.saturating_sub(2 * index);
            for week in reachable {
                for kind in [Kind::Sample, Kind::Mean] {
                    // The newest value can be from another week, if a player just left.
                    if kind == Kind::Sample && !self.reads[week] && index + 1 < values {
                        continue;
                    }
                    let step = (index, kind, week);
                    let cost = if index > 0 {
                        costs.before(self, step).map(|(_, cost)| cost)
                    } else if week + (OPENING_DAYS / 7) as usize >= start {
                        Some(0)
                    } else {
                        Some(LATE)
                    };
                    costs.set(step, cost);
                }
            }
        }

        let ends = ends.iter();
        let (newest, _) = ends
            .filter_map(|(step, more)| Some((*step, costs.get(*step)?.saturating_add(*more))))
            .min_by_key(|(_, cost)| *cost)?;
        let before = |step: &Step| costs.before(self, *step).map(|(step, _)| step);
        Some(std::iter::successors(Some(newest), before).collect())
    }
}

/// The lowest cost of each possible date, for the value and all values before it
struct Costs {
    weeks: usize,
    costs: Vec<u16>,
}

impl Costs {
    const NONE: u16 = u16::MAX;

    fn new(values: usize, weeks: usize) -> Self {
        Self {
            weeks,
            costs: vec![Self::NONE; values * 2 * weeks],
        }
    }

    fn place(&self, (index, kind, week): Step) -> usize {
        (index * 2 + usize::from(kind == Kind::Mean)) * self.weeks + week
    }

    fn get(&self, step: Step) -> Option<u16> {
        let cost = self.costs[self.place(step)];
        (cost != Self::NONE).then_some(cost)
    }

    fn set(&mut self, step: Step, cost: Option<u16>) {
        let place = self.place(step);
        self.costs[place] = cost.unwrap_or(Self::NONE);
    }

    /// The best date for the value before this one, and the total cost with it
    fn before(&self, search: &Search<'_>, step: Step) -> Option<(Step, u16)> {
        let mut best: Option<(Step, u16)> = None;
        search.before(step, |before, more| {
            if let Some(cost) = self.get(before).map(|x| x.saturating_add(more))
                && best.is_none_or(|(_, least)| cost < least)
            {
                best = Some((before, cost));
            }
        });
        best
    }
}

fn week_of_month(date: Vic3Date) -> u32 {
    u32::from(date.day() - 1) / 7
}

impl Timeline {
    /// Dates the values of one country. `None` when no dates fit.
    ///
    /// - `series`: the values of each statistic whose last value is from `last`, the longest first. A
    ///   shorter one starts later.
    /// - `sample_rate`: the rate of all `series`
    /// - `read_week`: the week of the month, from 0, in which the game samples this country under the
    ///   AI
    /// - `is_mean`: whether the value with this many values after it is known to be a mean
    pub(crate) fn new(
        series: &[&[f64]],
        sample_rate: i32,
        last: Vic3Date,
        read_week: u32,
        is_mean: impl Fn(usize) -> bool,
    ) -> Option<Self> {
        let start = Vic3Date::from_ymdh(1836, 1, 1, 0);
        let days = start.days_until(&last);
        let is_played = sample_rate <= WEEKLY;
        let count = series.first()?.len();
        let is_repeat = |index: usize| {
            index > 0
                && series.iter().all(|x| {
                    let index = (x.len() + index).checked_sub(count);
                    index.is_none_or(|i| i == 0 || x[i] == x[i - 1])
                })
        };
        // Values from before the last player joined come in groups of four equal ones. Count these
        // groups. The rest are weekly.
        let (units, weekly) = if is_played {
            let is_one = |x: &usize| (1..WEEKS_PER_MEAN).all(|i| is_repeat(x * WEEKS_PER_MEAN + i));
            let units = (0..count / WEEKS_PER_MEAN).take_while(is_one).count();
            (units, count - units * WEEKS_PER_MEAN)
        } else {
            (count, 0)
        };
        let per_unit = if is_played { WEEKS_PER_MEAN } else { 1 };
        let newer = |index: usize| count - (index + 1) * per_unit;
        let mut samples: Vec<_> = (0..weekly).map(|x| (x as i32 * 7, x)).collect();
        let Some(newest) = units.checked_sub(1) else {
            return Some(Self {
                last,
                samples,
                unplayed: Vec::new(),
            });
        };

        let weeks = (days / 7 + 1).max(0) as usize + 1;
        let age = |week: usize| (week as i32 * 7).min(days);
        let repeats: Vec<_> = (0..units).map(|x| is_repeat(x * per_unit)).collect();
        let search = Search {
            repeats: &repeats,
            is_mean: &|index| is_mean(newer(index)),
            reads: (0..weeks)
                .map(|x| week_of_month(last.add_days(-age(x))) == read_week)
                .collect(),
        };
        let start = days as usize / 7;
        let steps = if is_played {
            let samples = (weekly..weekly + 11)
                .filter(|x| search.reads.get(*x) == Some(&true) && !(search.is_mean)(newest))
                .map(|week| ((newest, Kind::Sample, week), 0));
            // Up to three weeks are lost when a player leaves, as they do not fill a mean.
            let means = (weekly..(weekly + 5).min(weeks))
                .map(|week| ((newest, Kind::Mean, week), (week - weekly) as u16));
            search.cheapest(&samples.chain(means).collect::<Vec<_>>(), start)?
        } else {
            // Most countries never had a player. Their dates follow from the calendar, which is far
            // faster than the search.
            let newest = (newest, Kind::Sample, 0);
            match search.only_samples(newest) {
                Some(steps) => steps,
                None => search.cheapest(&[(newest, 0)], start)?,
            }
        };
        samples.extend(
            steps
                .iter()
                .map(|(index, _, week)| (age(*week), newer(*index))),
        );

        let mut unplayed: Vec<(i32, i32)> = Vec::new();
        for run in steps.chunk_by(|a, b| a.1 == b.1).rev() {
            let ((_, kind, to), (_, _, from)) = (run[0], run[run.len() - 1]);
            if kind == Kind::Sample {
                match unplayed.last_mut() {
                    // A player for only a few months is more likely a filled gap.
                    Some((_, end)) if *end - age(from) <= 2 * MAX_SAMPLE_DAYS => *end = age(to),
                    _ => unplayed.push((age(from), age(to))),
                }
            }
        }
        Some(Self {
            last,
            samples,
            unplayed,
        })
    }

    /// The age in days and the index of each dated value of a statistic with this many values,
    /// oldest first
    pub(crate) fn date(&self, values: usize) -> Vec<(i32, usize)> {
        let samples = self.samples.iter().rev();
        samples
            .filter_map(|(age, newer)| Some((*age, values.checked_sub(newer + 1)?)))
            .collect()
    }

    /// Dates the population counts, oldest first, as age in days and index
    ///
    /// The game counts people daily or weekly, but can stop for years while the AI has a country. The
    /// save does not mark this gap, but the number of missing counts gives its length. For daily
    /// counts, if exactly one AI period is long enough, the gap ends where that period ends.
    /// Otherwise the place of the gap is unknown, and this returns only the counts since the last AI
    /// period.
    pub(crate) fn date_counts(
        &self,
        sample_rate: i32,
        last: Vic3Date,
        values: usize,
    ) -> Vec<(i32, usize)> {
        /// Counts can be missing or doubled for some days when control changes.
        const FEW_DAYS: i32 = 45;
        let days_per_value = (sample_rate / 4).max(1);
        let start = Vic3Date::from_ymdh(1836, 1, 1, 0);
        let days = start.days_until(&last);
        let missing = days - (values as i32 - 1) * days_per_value;

        // From here on, ages are from the last count.
        let later = last.days_until(&self.last);
        // The length of each AI period that a player ended, and the age of its end
        let ended = || {
            let periods = self.unplayed.iter();
            periods
                .filter(|(_, to)| *to > 0)
                .map(|(from, to)| (from - to, to - later))
        };
        let (gap, known) = if missing <= FEW_DAYS {
            (None, days)
        } else {
            let mut gaps = ended().filter(|(long, _)| long + 2 * MAX_SAMPLE_DAYS >= missing);
            match (gaps.next(), gaps.next()) {
                (Some((_, to)), None) if sample_rate <= 4 => (Some(to), days),
                _ => {
                    let last = ended().next_back();
                    (
                        None,
                        last.map_or(days, |(_, to)| (to - MAX_SAMPLE_DAYS).max(0)),
                    )
                }
            }
        };
        let date = |index: usize| {
            let age = (values - 1 - index) as i32 * days_per_value;
            match gap {
                Some(to) if age >= to => Some((age + missing, index)),
                _ => (age <= known).then_some((age.min(days), index)),
            }
        };
        (0..values).filter_map(date).collect()
    }

    pub(crate) fn last(&self) -> Vic3Date {
        self.last
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn date(day: i32) -> Vic3Date {
        Vic3Date::from_ymdh(1836, 1, 1, 0).add_days(day)
    }

    /// Imitates how the game writes a statistic. Each value is the day of its sample, so a test can
    /// compare it with the date that `Timeline` finds.
    struct Game {
        values: Vec<f64>,
        /// The day of the last sample
        last: i32,
    }

    impl Game {
        /// Nobody plays the country up to a day. `first` is the day after the last week of a player.
        fn unplayed(&mut self, first: i32, until: i32, read_week: u32) {
            let weeks = self.values.as_chunks::<4>().0.iter();
            self.values = weeks.map(|x| x.iter().sum::<f64>() / 4.0).collect();
            for day in (first..until).step_by(7) {
                let is_read = week_of_month(date(day)) == read_week;
                if is_read && (self.values.is_empty() || day - self.last >= 30) {
                    let old = self.values.last().copied();
                    let filled = (day - self.last) / 30 - 1;
                    self.values.extend((0..filled).filter_map(|_| old));
                    self.values.push(f64::from(day));
                    self.last = day;
                }
            }
        }

        fn played(&mut self, first: i32, until: i32) {
            self.values = self.values.iter().flat_map(|x| [*x; 4]).collect();
            for day in (first..until).step_by(7) {
                self.values.push(f64::from(day));
                self.last = day;
            }
        }

        fn timeline(&self, sample_rate: i32, read_week: u32) -> Timeline {
            let last = date(self.last);
            // As in prestige, only a mean has a fraction.
            let is_mean = |newer: usize| self.values[self.values.len() - 1 - newer].fract() != 0.0;
            let found = Timeline::new(&[&self.values], sample_rate, last, read_week, is_mean);
            let found = found.unwrap();
            assert!(found.samples.is_sorted_by_key(|(age, _)| *age));
            found
        }

        /// The most days between the date of a value and the day it was read on
        fn error(&self, timeline: &Timeline) -> i32 {
            let samples = timeline.date(self.values.len()).into_iter();
            let errors = samples.map(|(age, index)| {
                // The mean of four weeks is as old as the last of them.
                let mean = if self.values[index].fract() == 0.0 {
                    0
                } else {
                    10
                };
                (self.last - age - self.values[index] as i32 - mean).abs()
            });
            errors.max().unwrap()
        }
    }

    fn new_game() -> Game {
        Game {
            values: Vec::new(),
            last: 0,
        }
    }

    #[test]
    fn values_tell_when_a_person_played() {
        let mut game = new_game();
        game.unplayed(0, 3115, 1);
        let timeline = game.timeline(120, 1);
        assert_eq!(game.error(&timeline), 0);
        game.played(3115, 6230);
        assert_eq!(game.error(&game.timeline(28, 1)), 0);
        game.unplayed(6230, 8449, 1);
        assert!(game.error(&game.timeline(120, 1)) <= 28);
        game.played(8449, 9100);
        let timeline = game.timeline(28, 1);
        assert!(game.error(&timeline) <= 28);

        // Every value has a date, back to the start. A repeated value is one that fills a gap.
        let dates = timeline.date(game.values.len());
        let mut dated: Vec<_> = dates.iter().map(|(_, index)| game.values[*index]).collect();
        dated.dedup();
        let mut values = game.values.clone();
        values.dedup();
        assert_eq!(dated, values);
        assert!(9099 - dates[0].0 <= OPENING_DAYS);

        // The people are counted each day, but not from the day a person left until the next joined.
        let counts = 6230 + 651;
        let last = date(9099);
        // Both AI periods are long enough for this gap, so only the counts of the last player have a
        // known date.
        let ages = timeline.date_counts(4, last, counts);
        assert!((500..=651).contains(&ages.len()));
        assert_eq!(
            (ages[0].0, ages[ages.len() - 1].0),
            (ages.len() as i32 - 1, 0)
        );

        let mut game = new_game();
        game.played(0, 6230);
        game.unplayed(6230, 8449, 1);
        game.played(8449, 9100);
        let ages = game.timeline(28, 1).date_counts(4, last, counts);
        let day = |index: usize| 9099 - ages[index].0;
        assert_eq!([day(0), day(6100), day(6230)], [0, 6100, 8449]);
    }

    #[test]
    fn counts_that_start_late_are_kept() {
        // The AI has the country from the start. The game counts its people since 1837, and has done
        // so after the last sample of GDP.
        let mut game = new_game();
        game.unplayed(0, 3115, 1);
        let last = date(game.last + 21);
        let dates = game.timeline(120, 1).date_counts(28, last, 400);
        assert_eq!(
            (dates.len(), dates[0], dates[399]),
            (400, (399 * 7, 0), (0, 399))
        );
    }
}

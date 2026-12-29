//! Works out the dates of a country's statistics, such as GDP, in multiplayer saves.
//!
//! # The problem
//!
//! The save stores a statistic as a list of values, the date of the last value, and one sample
//! rate. Counting back from the last date works only if the rate never changed. Since version 1.15,
//! the rate depends on who controls the country. Older versions use one rate for all.
//!
//! | Controlled by | The game adds a value  |
//! |---------------|------------------------|
//! | A player      | every week             |
//! | The AI        | about once a month     |
//!
//! When control changes, the game converts the whole list to the new rate, by count and not by
//! date:
//!
//! - A player joins: every value is repeated four times. `[10, 20]` becomes
//!   `[10, 10, 10, 10, 20, 20, 20, 20]`.
//! - A player leaves: every four values become their mean. `[10, 11, 12, 13]` becomes `[11.5]`.
//!
//! Four weeks are not a month, so each change shifts the dates of all earlier values. Over a long
//! game, that adds up to years. The save does not record when control changed.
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
//! `Timeline::new` searches for the dates that agree best with the clues. Each unlikely event,
//! such as a change of control, has a cost, and the dates with the lowest total cost win. Where
//! several dates tie, it takes the middle one, so a date can be some weeks off.

use crate::{PdsDate, Vic3Date};

/// The `sample_rate` of a country that a person plays, a week in ticks
const WEEKLY: i32 = 28;
const WEEKS_PER_MEAN: usize = 4;

// What each unlikely event costs in the search

/// A player joins or leaves
const CHANGE: u32 = 10;
/// The first value is from later than the start of the game
const LATE: u32 = 8;
/// A value repeats without a gap to fill, which happens in small countries where little changes
const SAME: u32 = 12;
/// The calendar has a gap, but the old value is not repeated to fill it
const NOT_FILLED: u32 = 30;

/// The longest time between two samples
const MAX_SAMPLE_DAYS: i32 = 63;

/// A series has its first values in the first weeks of the game
const OPENING_DAYS: i32 = 42;

/// When a country's figures are from
#[derive(Debug, Clone, PartialEq)]
pub struct Timeline {
    /// The last sample
    last: Vic3Date,
    /// Days before the last sample, and the number of values after it, newest first
    samples: Vec<(i32, usize)>,
    /// The times without a player, from their first sample to their last, oldest first
    unplayed: Vec<(i32, i32)>,
}

/// What a value is
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
enum Kind {
    /// The figure of one day, without a player
    Sample,
    /// The mean of four weeks with one
    Mean,
}

/// One way to date a value: its index, what it is, and its age in weeks
type Step = (usize, Kind, usize);

struct Search<'a> {
    /// Whether a value is the same as the one before it
    repeats: &'a [bool],
    is_mean: &'a dyn Fn(usize) -> bool,
    /// By age in weeks, whether the game reads the figures of a country without a player
    reads: Vec<bool>,
}

impl Search<'_> {
    /// The ways to date the value before this one, and what each costs
    fn before(&self, (index, kind, week): Step, mut visit: impl FnMut(Step, u32)) {
        let repeat = |a: usize| if self.repeats[a] { SAME } else { 0 };
        let mut go = |values: usize, kind: Kind, weeks: usize, cost: u32| {
            let Some(before) = index.checked_sub(values) else {
                return;
            };
            let week = week + weeks;
            let is_known = match kind {
                Kind::Sample => !(self.is_mean)(before) && self.reads.get(week) == Some(&true),
                Kind::Mean => week < self.reads.len(),
            };
            if is_known {
                visit((before, kind, week), cost);
            }
        };
        if index == 0 {
            return;
        }
        let is_filled = |values: usize| {
            (1..values).all(|x| index >= values && self.repeats[index - values + x])
        };
        match kind {
            Kind::Mean => {
                go(1, Kind::Mean, 4, repeat(index));
                // The first mean can hold weeks that repeat the last sample.
                for weeks in 3..=7 {
                    go(1, Kind::Sample, weeks, CHANGE + repeat(index));
                }
                for weeks in 6..=13 {
                    if is_filled(2) {
                        go(2, Kind::Sample, weeks, CHANGE + repeat(index));
                    }
                }
            }
            Kind::Sample => {
                let values = |weeks: usize| (weeks * 7 / 30).max(1);
                let cost = |weeks: usize| {
                    let filled = if is_filled(values(weeks)) {
                        0
                    } else {
                        NOT_FILLED
                    };
                    filled + repeat(index)
                };
                let mut reads = (1..=13).filter(|x| self.reads.get(week + x) == Some(&true));
                if let Some(first) = reads.next() {
                    if first * 7 >= 30 {
                        go(values(first), Kind::Sample, first, cost(first));
                    }
                    // The first was too soon after the one before it.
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

    /// The samples up to the first one, newest first, if there are only samples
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
}

/// The least that each way to date a value costs, up to one end
struct Costs {
    weeks: usize,
    costs: Vec<u32>,
}

impl Costs {
    const NONE: u32 = u32::MAX;

    fn new(values: usize, weeks: usize) -> Self {
        Self {
            weeks,
            costs: vec![Self::NONE; values * 2 * weeks],
        }
    }

    fn place(&self, (index, kind, week): Step) -> usize {
        (index * 2 + usize::from(kind == Kind::Mean)) * self.weeks + week
    }

    fn get(&self, step: Step) -> Option<u32> {
        let cost = self.costs[self.place(step)];
        (cost != Self::NONE).then_some(cost)
    }

    fn lower(&mut self, step: Step, cost: u32) {
        let place = self.place(step);
        self.costs[place] = self.costs[place].min(cost);
    }
}

fn week_of_month(date: Vic3Date) -> u32 {
    u32::from(date.day() - 1) / 7
}

impl Timeline {
    /// `None` when no dates fit the values.
    ///
    /// - `figures`: lists of values with the same dates, counted from their ends, the longest first.
    ///   All are the same as the value before only if the game wrote that one again.
    /// - `sample_rate`: of all figures. `last` is the date of their last value.
    /// - `read_week`: the week of the month, from 0, in which the game reads a country without a
    ///   player.
    /// - `is_mean`: whether a value is known to be the mean of several, given the number of values
    ///   after it.
    pub(crate) fn new(
        figures: &[&[f64]],
        sample_rate: i32,
        last: Vic3Date,
        read_week: u32,
        is_mean: impl Fn(usize) -> bool,
    ) -> Option<Self> {
        let start = Vic3Date::from_ymdh(1836, 1, 1, 0);
        let days = start.days_until(&last);
        let is_played = sample_rate <= WEEKLY;
        let count = figures.first()?.len();
        let is_repeat = |index: usize| {
            index > 0
                && figures.iter().all(|x| {
                    let index = (x.len() + index).checked_sub(count);
                    index.is_none_or(|i| i == 0 || x[i] == x[i - 1])
                })
        };
        // The values that are not weeks, one of each four
        let (units, last_week) = if is_played {
            let is_one = |x: &usize| (1..WEEKS_PER_MEAN).all(|i| is_repeat(x * WEEKS_PER_MEAN + i));
            let units = (0..count / WEEKS_PER_MEAN).take_while(is_one).count();
            (units, (count - units * WEEKS_PER_MEAN).checked_sub(1)?)
        } else {
            (count, 0)
        };
        let per_unit = if is_played { WEEKS_PER_MEAN } else { 1 };
        let newer = |index: usize| count - (index + 1) * per_unit;
        let repeats: Vec<_> = (0..units).map(|x| is_repeat(x * per_unit)).collect();
        let mut samples = Vec::new();
        if is_played {
            samples.extend((0..=last_week).map(|x| (x as i32 * 7, x)));
        }
        let Some(newest) = units.checked_sub(1) else {
            return Some(Self {
                last,
                samples,
                unplayed: Vec::new(),
            });
        };

        let weeks = (days / 7 + 1).max(0) as usize + 1;
        let date = |week: usize| last.add_days(-(week as i32 * 7).min(days));
        let search = Search {
            repeats: &repeats,
            is_mean: &|index| is_mean(newer(index)),
            reads: (0..weeks)
                .map(|x| week_of_month(date(x)) == read_week)
                .collect(),
        };

        // A country that no person ever played has nothing but samples, and small ones have many that
        // are the same.
        if !is_played && let Some(steps) = search.only_samples((newest, Kind::Sample, 0)) {
            let samples = steps.iter();
            return Some(Self {
                last,
                samples: samples
                    .map(|(index, _, week)| ((*week as i32 * 7).min(days), newer(*index)))
                    .collect(),
                unplayed: Vec::new(),
            });
        }

        let mut to_end = Costs::new(units, weeks);
        if is_played {
            for week in last_week + 1..(last_week + 12).min(weeks) {
                if search.reads[week] && !(search.is_mean)(newest) {
                    to_end.lower((newest, Kind::Sample, week), 0);
                }
                // The means of a player end where the weeks begin, but for a few weeks too few to
                // make one.
                if week <= last_week + 5 {
                    let gap = week - last_week - 1;
                    to_end.lower((newest, Kind::Mean, week), gap as u32);
                }
            }
        } else {
            to_end.lower((newest, Kind::Sample, 0), 0);
        }
        let steps = |index: usize| {
            let kinds = [Kind::Sample, Kind::Mean];
            kinds
                .into_iter()
                .flat_map(move |kind| (0..weeks).map(move |week| (index, kind, week)))
        };
        for step in (0..=newest).rev().flat_map(steps) {
            if let Some(cost) = to_end.get(step) {
                search.before(step, |x, more| to_end.lower(x, cost + more));
            }
        }

        let at_start = |week: usize| {
            if days - week as i32 * 7 <= OPENING_DAYS {
                0
            } else {
                LATE
            }
        };
        let best = steps(0)
            .filter_map(|x| Some(to_end.get(x)? + at_start(x.2)))
            .min()?;
        let mut from_start = Costs::new(units, weeks);
        for (_, kind, week) in steps(0) {
            from_start.lower((0, kind, week), at_start(week));
        }
        // By value, the first and last week and the kinds of all ways that cost the least
        let mut found: Vec<(usize, usize, usize, Option<Kind>)> = Vec::new();
        for index in 0..=newest {
            let mut range: Option<(usize, usize, Option<Kind>)> = None;
            for step in steps(index) {
                let Some(after) = to_end.get(step) else {
                    continue;
                };
                let mut cost = from_start.get(step).unwrap_or(Costs::NONE);
                search.before(step, |x, more| {
                    let before = from_start.get(x);
                    cost = cost.min(before.map_or(Costs::NONE, |x| x + more));
                });
                if cost == Costs::NONE {
                    continue;
                }
                from_start.lower(step, cost);
                if cost + after == best {
                    let (_, kind, week) = step;
                    range = Some(match range {
                        None => (week, week, Some(kind)),
                        Some((low, high, other)) => {
                            let kind = other.filter(|x| *x == kind);
                            (low.min(week), high.max(week), kind)
                        }
                    });
                }
            }
            found.extend(range.map(|(low, high, kind)| (index, low, high, kind)));
        }

        // Where several days fit, the middle one is the least wrong.
        let age = |low: usize, high: usize| (((low + high) * 7 / 2) as i32).min(days);
        for (index, low, high, _) in found.iter().rev() {
            samples.push((age(*low, *high), newer(*index)));
        }
        // No date goes back where two ways that both fit cross.
        let ages: Vec<_> = samples.iter().map(|(age, _)| *age).collect();
        let mut oldest = days;
        let limits = ages.iter().rev().map(|age| {
            oldest = oldest.min(*age);
            oldest
        });
        let limits: Vec<_> = limits.collect();
        let mut newest = 0;
        for ((age, _), limit) in samples.iter_mut().zip(limits.iter().rev()) {
            newest = newest.max(*age);
            *age = (newest + limit) / 2;
        }
        let mut unplayed: Vec<(i32, i32)> = Vec::new();
        for run in found.chunk_by(|a, b| (a.3 == Some(Kind::Mean)) == (b.3 == Some(Kind::Mean))) {
            let ((_, low, high, kind), (_, end_low, end_high, _)) = (run[0], run[run.len() - 1]);
            if kind != Some(Kind::Mean) {
                let (from, to) = (age(low, high), age(end_low, end_high));
                match unplayed.last_mut() {
                    // A single mean between them is one of several ways to fill a gap.
                    Some((_, before)) if *before - from <= 2 * MAX_SAMPLE_DAYS => *before = to,
                    _ => unplayed.push((from, to)),
                }
            }
        }
        Some(Self {
            last,
            samples,
            unplayed,
        })
    }

    /// The dates of the values of a figure, by index, oldest first
    pub(crate) fn date(&self, values: usize) -> Vec<(i32, usize)> {
        let index =
            |(age, newer): (i32, usize)| Some((age, (values.checked_sub(1)?).checked_sub(newer)?));
        self.samples
            .iter()
            .rev()
            .filter_map(|x| index(*x))
            .collect()
    }

    /// The dates of the population values, by index, oldest first
    ///
    /// The game counts people daily or weekly, so most dates follow from the last one. But it can
    /// stop counting for years while the AI controls a country. When a player joins, the counts go
    /// on, and nothing marks the gap.
    ///
    /// The number of missing values gives the length of the gap, and the times without a player
    /// show where it can be. If it fits in more than one of them, the values that could be on
    /// either side are left out.
    pub(crate) fn date_counts(
        &self,
        sample_rate: i32,
        last: Vic3Date,
        values: usize,
    ) -> Vec<(i32, usize)> {
        /// Values are lost or written twice as persons come and go, but only for a few days.
        const FEW_DAYS: i32 = 45;
        let days_per_value = (sample_rate / 4).max(1);
        let start = Vic3Date::from_ymdh(1836, 1, 1, 0);
        let days = start.days_until(&last);
        let covered = (values as i32 - 1) * days_per_value;
        let missing = days - covered;

        // From here on, ages are from the last count.
        let later = last.days_until(&self.last);
        let first = self.samples.last().map_or(days, |(age, _)| age - later);
        let is_young = days - first >= missing - 2 * MAX_SAMPLE_DAYS;
        let joined = || {
            self.unplayed
                .iter()
                .map(|(from, to)| (from - to, to - later))
        };
        // Counted for the first time as a person joined
        let is_first = || joined().any(|(_, to)| (covered - to).abs() <= 2 * MAX_SAMPLE_DAYS);
        let (gap, known) = if missing <= FEW_DAYS || is_young || is_first() {
            (None, days)
        } else {
            let mut gaps =
                joined().filter(|(long, to)| *to > 0 && long + 2 * MAX_SAMPLE_DAYS >= missing);
            match (gaps.next(), gaps.next()) {
                (Some((_, to)), None) if sample_rate <= 4 => (Some(to), days),
                _ => (
                    None,
                    joined()
                        .next_back()
                        .map_or(days, |(_, to)| (to - MAX_SAMPLE_DAYS).max(0)),
                ),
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

    /// What the game does to a figure whose value is the day it was read on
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
            let found = Timeline::new(&[&self.values], sample_rate, last, read_week, |_| false);
            let found = found.unwrap();
            assert!(found.samples.is_sorted_by_key(|(age, _)| *age));
            found
        }

        /// The most days between the date of a sample and the day it was read on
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

    #[test]
    fn values_tell_when_a_person_played() {
        let new = || Game {
            values: Vec::new(),
            last: 0,
        };
        let mut game = new();
        game.unplayed(0, 3115, 1);
        assert_eq!(game.error(&game.timeline(120, 1)), 0);
        game.played(3115, 6230);
        assert_eq!(game.error(&game.timeline(28, 1)), 0);
        game.unplayed(6230, 8449, 1);
        assert!(game.error(&game.timeline(120, 1)) <= 28);
        game.played(8449, 9100);
        let timeline = game.timeline(28, 1);
        assert!(game.error(&timeline) <= 28);

        // The people are counted each day, but not from the day a person left until the next joined.
        let counts = 6230 + 651;
        let last = date(9099);
        // That could be before either person here.
        let ages = timeline.date_counts(4, last, counts);
        assert!((500..=651).contains(&ages.len()));
        assert_eq!(
            (ages[0].0, ages[ages.len() - 1].0),
            (ages.len() as i32 - 1, 0)
        );

        let mut game = new();
        game.played(0, 6230);
        game.unplayed(6230, 8449, 1);
        game.played(8449, 9100);
        let ages = game.timeline(28, 1).date_counts(4, last, counts);
        let day = |index: usize| 9099 - ages[index].0;
        assert_eq!([day(0), day(6100), day(6230)], [0, 6100, 8449]);

        // Two ways fit here, and they cross.
        let mut game = new();
        game.unplayed(0, 2420, 1);
        game.played(2420, 3080);
        game.unplayed(3080, 4066, 1);
        game.played(4066, 5972);
        game.timeline(28, 1);
    }
}

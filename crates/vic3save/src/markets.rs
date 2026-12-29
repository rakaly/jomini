use crate::models::id;
use arena_serde::{Arena, ArenaDeserialize};
use serde::{Deserialize, Deserializer, de::Visitor};
use std::collections::{BTreeMap, HashMap};
use std::fmt;

id!(
    /// The position of a good in `common/goods`, from 0. The game numbers them when
    /// it starts, so the names have to come from the game files of the version of the
    /// save: a version that adds a good moves those after it.
    Vic3Good
);

#[derive(Debug, Deserialize, PartialEq, Default)]
pub struct BuildingGoods {
    pub goods: HashMap<Vic3Good, Vic3GoodValue>,
}

#[derive(Debug, PartialEq)]
pub enum Vic3GoodValue {
    F64(f64),

    /// New way to represent goods starting in vic3 patch 1.9
    Object(Vic3GoodValueObject),
}

impl Vic3GoodValue {
    pub fn value(&self) -> f64 {
        match self {
            Vic3GoodValue::F64(val) => *val,
            Vic3GoodValue::Object(obj) => obj.value,
        }
    }
}

#[derive(Debug, Deserialize, PartialEq)]
pub struct Vic3GoodValueObject {
    pub value: f64,
}

struct GoodValueVisitor;

impl<'de> Visitor<'de> for GoodValueVisitor {
    type Value = Vic3GoodValue;

    fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
        formatter.write_str("a float or an object with a value field")
    }

    fn visit_f64<E>(self, v: f64) -> Result<Self::Value, E>
    where
        E: serde::de::Error,
    {
        Ok(Vic3GoodValue::F64(v))
    }

    fn visit_map<A>(self, map: A) -> Result<Self::Value, A::Error>
    where
        A: serde::de::MapAccess<'de>,
    {
        let obj =
            Vic3GoodValueObject::deserialize(serde::de::value::MapAccessDeserializer::new(map))?;
        Ok(Vic3GoodValue::Object(obj))
    }

    fn visit_str<E>(self, v: &str) -> Result<Self::Value, E>
    where
        E: serde::de::Error,
    {
        let float_value: f64 = v.parse().map_err(serde::de::Error::custom)?;
        Ok(Vic3GoodValue::F64(float_value))
    }

    fn visit_i64<E>(self, v: i64) -> Result<Self::Value, E>
    where
        E: serde::de::Error,
    {
        Ok(Vic3GoodValue::F64(v as f64))
    }

    fn visit_u64<E>(self, v: u64) -> Result<Self::Value, E>
    where
        E: serde::de::Error,
    {
        Ok(Vic3GoodValue::F64(v as f64))
    }
}

impl<'de> Deserialize<'de> for Vic3GoodValue {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        deserializer.deserialize_map(GoodValueVisitor)
    }
}

impl<'bump> ArenaDeserialize<'bump> for Vic3GoodValue {
    fn deserialize_in_arena<'de, D: Deserializer<'de>>(
        deserializer: D,
        _: &'bump Arena,
    ) -> Result<Self, D::Error> {
        Self::deserialize(deserializer)
    }
}

#[derive(Debug, Deserialize, PartialEq)]
pub struct Vic3Building {
    pub building: String,
    pub state: u32,
    #[serde(default)]
    pub input_goods: BuildingGoods,
    #[serde(default)]
    pub output_goods: BuildingGoods,
    #[serde(default)]
    pub goods_cost: f64,
    #[serde(default)]
    pub goods_sales: f64,
    #[serde(default)]
    pub staffing: f64,
    #[serde(default)]
    pub level: i32,
}

/// The weekly amount and total price of one good, from a building that buys or
/// sells only that good
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Vic3Trade {
    pub good: Vic3Good,
    /// Units a week
    pub units: f64,
    /// Pounds a week
    pub total: f64,
}

impl Vic3Trade {
    /// `None` for a total of several goods, as the save does not say what each of
    /// them cost, and for a building that has not paid or earned anything yet.
    pub(crate) fn new(goods: impl Iterator<Item = (Vic3Good, f64)>, total: f64) -> Option<Self> {
        let mut goods = goods.filter(|(_, units)| *units > 0.0);
        let (good, units) = goods.next()?;
        (goods.next().is_none() && total > 0.0).then_some(Vic3Trade { good, units, total })
    }
}

impl Vic3Building {
    /// The purchase of a building that uses one good, and the sale of one that makes
    /// one good, for [`mean_prices`]
    pub fn trades(&self) -> impl Iterator<Item = Vic3Trade> {
        let trade = |goods: &BuildingGoods, total| {
            Vic3Trade::new(goods.goods.iter().map(|(x, y)| (*x, y.value())), total)
        };
        let used = trade(&self.input_goods, self.goods_cost);
        used.into_iter()
            .chain(trade(&self.output_goods, self.goods_sales))
    }
}

/// The mean price of each good in pounds, weighted by units.
///
/// The save has no prices of the market of a country. It has only what each building
/// paid and earned for all its goods together, so only a building with a single good
/// shows a price.
///
/// Leave out goods with `local = yes` in `common/goods`, such as electricity. Each
/// state has its own price for them.
pub fn mean_prices(trades: impl IntoIterator<Item = Vic3Trade>) -> BTreeMap<Vic3Good, f64> {
    let mut sums: BTreeMap<Vic3Good, (f64, f64)> = BTreeMap::new();
    for trade in trades {
        let (units, total) = sums.entry(trade.good).or_default();
        *units += trade.units;
        *total += trade.total;
    }
    let prices = sums.into_iter();
    prices
        .map(|(good, (units, total))| (good, total / units))
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_buildings_that_trade_one_good_give_a_price() {
        let trade = |goods: &[(u32, f64)], total| {
            Vic3Trade::new(goods.iter().map(|(x, y)| (Vic3Good::new(*x), *y)), total)
        };
        let trades = [
            trade(&[(1, 10.0)], 200.0),
            trade(&[(1, 30.0), (2, 0.0)], 1000.0),
            // The rest of this sum would be a price of 2, if this one paid what others do for 1.
            trade(&[(1, 1.0), (2, 1.0)], 90.0),
            // It paid nothing yet.
            trade(&[(3, 1.0)], 0.0),
        ];
        let prices = mean_prices(trades.into_iter().flatten());
        assert_eq!(prices, BTreeMap::from([(Vic3Good::new(1), 30.0)]));
    }
}

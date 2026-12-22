use crate::models::{
    CountryId, GoodName, MarketId,
    de::{Maybe, slot_position},
};
use arena_serde::{ArenaDeserialize, ArenaSeed};
use serde::{Deserialize, de};
use std::fmt;

#[derive(Debug, PartialEq, ArenaDeserialize)]
pub struct TradeManager<'bump> {
    #[arena(deserialize_with = "deserialize_trades")]
    pub database: TradeDatabase<'bump>,
}

impl<'bump> TradeManager<'bump> {}

#[derive(Debug, PartialEq)]
pub struct TradeDatabase<'bump> {
    ids: &'bump [TradeId],
    values: &'bump [Option<TradeEntry<'bump>>],
}

impl<'bump> TradeDatabase<'bump> {
    /// Returns an iterator over all trades in the database
    pub fn iter(&self) -> impl Iterator<Item = &TradeEntry<'bump>> {
        self.values.iter().filter_map(|x| x.as_ref())
    }
}

#[derive(
    Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, Deserialize, Default, ArenaDeserialize,
)]
#[serde(transparent)]
pub struct TradeId(u32);

impl TradeId {
    #[inline]
    pub fn new(id: u32) -> Self {
        TradeId(id)
    }

    #[inline]
    pub fn value(self) -> u32 {
        self.0
    }
}

#[derive(Debug, ArenaDeserialize, PartialEq)]
pub struct TradeEntry<'bump> {
    /// The country that trades, since 1.4. Earlier versions record it in
    /// [`TradePath::country`], so use [`TradePathDatabase::trader`].
    #[arena(alias = "trade_owner")]
    pub owner: Option<CountryId>,
    /// The markets that the good moves between.
    #[arena(alias = "trade_path")]
    pub path: Option<TradePathId>,
    /// A number that the trades of a country share. It is not an amount of
    /// trade capacity, see `size`.
    pub capacity: u32,
    /// The trade capacity assigned to the trade.
    #[arena(default)]
    pub size: f64,
    #[arena(default)]
    pub power: f64,
    /// Units of the good moved last month. A country can have more than one
    /// trade of the same good on the same path.
    #[arena(default)]
    pub effect: f64,
    /// The trade capacity used last month.
    #[arena(default)]
    pub cached: f64,
    pub which: GoodName<'bump>,
}

/// The ways between two markets that trades take.
#[derive(Debug, Default, PartialEq, ArenaDeserialize)]
pub struct TradePathManager<'bump> {
    #[arena(default, deserialize_with = "deserialize_trade_paths")]
    pub database: TradePathDatabase<'bump>,
}

#[derive(Debug, Default, PartialEq)]
pub struct TradePathDatabase<'bump> {
    ids: &'bump [TradePathId],
    values: &'bump [Option<TradePath>],
}

impl TradePathDatabase<'_> {
    pub fn get(&self, id: TradePathId) -> Option<&TradePath> {
        self.values[slot_position(self.ids, id, id.value())?].as_ref()
    }

    /// The country that trades, in a save of any version.
    pub fn trader(&self, trade: &TradeEntry) -> Option<CountryId> {
        trade.owner.or_else(|| self.get(trade.path?)?.country)
    }
}

#[derive(
    Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, Deserialize, Default, ArenaDeserialize,
)]
#[serde(transparent)]
pub struct TradePathId(u32);

impl TradePathId {
    #[inline]
    pub fn new(id: u32) -> Self {
        TradePathId(id)
    }

    #[inline]
    pub fn value(self) -> u32 {
        self.0
    }
}

#[derive(Debug, Clone, Copy, PartialEq, ArenaDeserialize)]
pub struct TradePath {
    /// The market that the goods leave. They are bought at its price.
    pub from: MarketId,
    /// The market that the goods arrive in.
    pub to: MarketId,
    /// The country that has all trades on the path. `None` since 1.4, where
    /// countries share a path and [`TradeEntry::owner`] has the country. See
    /// [`TradePathDatabase::trader`].
    pub country: Option<CountryId>,
}

fn deserialize_trade_paths<'de, 'bump, D>(
    deserializer: D,
    allocator: &'bump arena_serde::Arena,
) -> Result<TradePathDatabase<'bump>, D::Error>
where
    D: serde::Deserializer<'de>,
{
    struct TradePathVisitor<'bump>(&'bump arena_serde::Arena);

    impl<'de, 'bump> de::Visitor<'de> for TradePathVisitor<'bump> {
        type Value = TradePathDatabase<'bump>;

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("a map containing trade paths")
        }

        fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
        where
            A: de::MapAccess<'de>,
        {
            let mut ids = bumpalo::collections::Vec::with_capacity_in(4096, self.0);
            let mut values = bumpalo::collections::Vec::with_capacity_in(4096, self.0);
            while let Some((key, value)) = map.next_entry_seed(
                ArenaSeed::new(self.0),
                ArenaSeed::<Maybe<TradePath>>::new(self.0),
            )? {
                ids.push(key);
                values.push(value.into_value());
            }

            Ok(TradePathDatabase {
                ids: ids.into_bump_slice(),
                values: values.into_bump_slice(),
            })
        }
    }

    deserializer.deserialize_map(TradePathVisitor(allocator))
}

#[inline]
fn deserialize_trades<'de, 'bump, D>(
    deserializer: D,
    allocator: &'bump arena_serde::Arena,
) -> Result<TradeDatabase<'bump>, D::Error>
where
    D: serde::Deserializer<'de>,
{
    struct TradeDatabaseVisitor<'bump>(&'bump arena_serde::Arena);

    impl<'de, 'bump> de::Visitor<'de> for TradeDatabaseVisitor<'bump> {
        type Value = TradeDatabase<'bump>;

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("a map containing trade entries")
        }

        fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
        where
            A: de::MapAccess<'de>,
        {
            let mut trade_ids = bumpalo::collections::Vec::with_capacity_in(4096, self.0);
            let mut trade_values = bumpalo::collections::Vec::with_capacity_in(4096, self.0);
            while let Some((key, value)) = map.next_entry_seed(
                ArenaSeed::new(self.0),
                ArenaSeed::<Maybe<TradeEntry<'bump>>>::new(self.0),
            )? {
                trade_ids.push(key);
                trade_values.push(value.into_value());
            }

            let ids = trade_ids.into_bump_slice();
            let values = trade_values.into_bump_slice();
            Ok(TradeDatabase { ids, values })
        }
    }

    deserializer.deserialize_map(TradeDatabaseVisitor(allocator))
}

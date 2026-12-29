use crate::models::{CountryId, GoodName, MarketId, SlotDatabase, de::Maybe};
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
    /// Returns an iterator over all trades in the database and their IDs
    pub fn iter(&self) -> impl Iterator<Item = (TradeId, &TradeEntry<'bump>)> {
        let entries = self.ids.iter().zip(self.values);
        entries.filter_map(|(id, value)| Some((*id, value.as_ref()?)))
    }

    /// Returns an iterator over all trades in the database
    pub fn values(&self) -> impl Iterator<Item = &TradeEntry<'bump>> {
        self.values.iter().flatten()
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
    /// [`TradePath::country`], so use [`TradePathManager::trader`].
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
    #[arena(default)]
    pub database: TradePathDatabase<'bump>,
}

impl TradePathManager<'_> {
    /// The country that trades, in a save of any version.
    pub fn trader(&self, trade: &TradeEntry) -> Option<CountryId> {
        trade
            .owner
            .or_else(|| self.database.get(trade.path?)?.country)
    }
}

pub type TradePathDatabase<'bump> = SlotDatabase<'bump, TradePathId, TradePath>;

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

impl From<TradePathId> for u32 {
    fn from(id: TradePathId) -> Self {
        id.0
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
    /// [`TradePathManager::trader`].
    pub country: Option<CountryId>,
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

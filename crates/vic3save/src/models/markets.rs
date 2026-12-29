use crate::markets::Vic3Good;
use arena_serde::ArenaDeserialize;
use pdx_save::deserialize_pairs;

#[derive(Debug, Default, PartialEq, ArenaDeserialize)]
pub struct Markets<'bump> {
    /// The market where the trade centers of all countries buy and sell. It came
    /// with version 1.9, and is empty in older saves.
    #[arena(default)]
    pub world_market: WorldMarket<'bump>,
}

#[derive(Debug, Default, PartialEq, ArenaDeserialize)]
pub struct WorldMarket<'bump> {
    #[arena(default)]
    price_trend: PriceTrend<'bump>,
}

#[derive(Debug, Default, PartialEq, ArenaDeserialize)]
struct PriceTrend<'bump> {
    #[arena(default, deserialize_with = "deserialize_pairs")]
    channels: &'bump [(Vic3Good, PriceChannel<'bump>)],
}

/// The weekly prices of the last year, as a ring: each new price replaces the
/// oldest.
#[derive(Debug, PartialEq, ArenaDeserialize)]
struct PriceChannel<'bump> {
    /// How many prices were written since the start of the game
    index: usize,
    values: &'bump [f64],
}

impl WorldMarket<'_> {
    /// The last weekly price of each good, in pounds. The game sets it from what the
    /// trade centers import and export, and keeps it within 75% of the base price.
    ///
    /// Without gold and the goods that have a market in each state, such as
    /// electricity. A good that nobody exports stands at the upper end.
    pub fn prices(&self) -> impl Iterator<Item = (Vic3Good, f64)> {
        self.price_trend.channels.iter().filter_map(|(good, x)| {
            let last = x.index.checked_sub(1)?.checked_rem(x.values.len())?;
            Some((*good, x.values[last]))
        })
    }
}

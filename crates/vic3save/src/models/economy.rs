use super::{StateId, id};
use crate::{
    WholeNumber,
    markets::{Vic3Good, Vic3GoodValue, Vic3Trade},
};
use arena_serde::ArenaDeserialize;
use pdx_save::deserialize_pairs;

id!(PopId);
id!(BuildingId);

/// People of one state who share a profession, a workplace, a culture and a
/// religion.
#[derive(Debug, Clone, Copy, PartialEq, ArenaDeserialize)]
pub struct Pop {
    /// The people who can work, without those who depend on them. The game
    /// leaves out a zero.
    #[arena(default)]
    pub workforce: WholeNumber,
    pub location: StateId,
    /// `None` for those without work. It can be in another state than the pop.
    pub workplace: Option<BuildingId>,
}

/// All levels of one kind of building in a state.
#[derive(Debug, PartialEq, ArenaDeserialize)]
pub struct Building<'bump> {
    /// The key of the kind, such as `building_steel_mill`.
    #[arena(rename = "building")]
    pub kind: &'bump str,
    pub state: StateId,
    #[arena(default)]
    pub input_goods: Goods<'bump>,
    #[arena(default)]
    pub output_goods: Goods<'bump>,
    /// What all the goods that it used cost, in pounds a week.
    #[arena(default)]
    pub goods_cost: f64,
    /// What all the goods that it made earned, in pounds a week.
    #[arena(default)]
    pub goods_sales: f64,
}

impl Building<'_> {
    /// Of the good that it used and of the one that it made, where each is the only one. They
    /// give [`mean_prices`](crate::markets::mean_prices).
    pub fn trades(&self) -> impl Iterator<Item = Vic3Trade> {
        let trade = |goods: &Goods<'_>, total| Vic3Trade::new(goods.iter(), total);
        let used = trade(&self.input_goods, self.goods_cost);
        used.into_iter()
            .chain(trade(&self.output_goods, self.goods_sales))
    }
}

/// Amounts of goods
#[derive(Debug, Default, PartialEq, ArenaDeserialize)]
pub struct Goods<'bump> {
    #[arena(default, deserialize_with = "deserialize_pairs")]
    goods: &'bump [(Vic3Good, Vic3GoodValue)],
}

impl Goods<'_> {
    /// Units a week
    pub fn iter(&self) -> impl Iterator<Item = (Vic3Good, f64)> {
        self.goods
            .iter()
            .map(|(good, amount)| (*good, amount.value()))
    }
}

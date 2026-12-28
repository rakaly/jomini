use super::{StateId, id};
use crate::{WholeNumber, markets::Vic3GoodValue};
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
    pub output_goods: Goods<'bump>,
}

/// Amounts of goods, each with the position of the good in `common/goods`,
/// from 0. The game numbers them when it starts, so a version that adds a good
/// moves those after it.
#[derive(Debug, Default, PartialEq, ArenaDeserialize)]
pub struct Goods<'bump> {
    #[arena(default, deserialize_with = "deserialize_pairs")]
    goods: &'bump [(u32, Vic3GoodValue)],
}

impl Goods<'_> {
    /// Units a week, by position of the good.
    pub fn iter(&self) -> impl Iterator<Item = (u32, f64)> {
        self.goods
            .iter()
            .map(|(good, amount)| (*good, amount.value()))
    }
}

use crate::Eu5Date;
use crate::models::GoodAmounts;
use crate::models::ReligionId;
use crate::models::bstr::BStr;
use crate::models::{
    CharacterId, Color, LocationId,
    de::{Maybe, StringOr, deserialize_pairs_opt},
};
use arena_serde::{ArenaDeserialize, ArenaSeed};
use serde::{
    Deserialize, Deserializer,
    de::{DeserializeSeed, value::MapAccessDeserializer},
};
use std::ops::IndexMut;
use std::{collections::HashMap, fmt, num::NonZeroU32, ops::Index};

/// A country ID as stored in the save file; may be [CountryId::DUMMY]
///
/// Consider [CountryId::real_id]
#[derive(
    Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, ArenaDeserialize, Deserialize,
)]
pub struct CountryId(u32);

impl CountryId {
    const DUMMY: CountryId = CountryId(0);

    #[inline]
    pub fn new(id: u32) -> Self {
        CountryId(id)
    }

    #[inline]
    pub fn value(self) -> u32 {
        self.0
    }

    #[inline]
    pub fn is_dummy(&self) -> bool {
        *self == CountryId::DUMMY
    }

    #[inline]
    pub fn real_id(&self) -> Option<RealCountryId> {
        NonZeroU32::new(self.0).map(RealCountryId)
    }
}

impl Default for CountryId {
    fn default() -> Self {
        CountryId::DUMMY
    }
}

/// A country ID that is not [CountryId::DUMMY]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct RealCountryId(NonZeroU32);

impl RealCountryId {
    #[inline]
    pub fn country_id(self) -> CountryId {
        CountryId(self.0.get())
    }
}

impl From<RealCountryId> for CountryId {
    #[inline]
    fn from(real: RealCountryId) -> Self {
        real.country_id()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct CountryIdx(NonZeroU32);

impl CountryIdx {
    #[inline]
    fn index(self) -> usize {
        self.0.get() as usize - 1
    }

    #[inline]
    fn from_index(index: usize) -> Self {
        CountryIdx(NonZeroU32::new(index as u32 + 1).unwrap())
    }

    #[inline]
    pub fn value(self) -> u32 {
        self.0.get()
    }

    #[inline]
    pub fn from_value(v: u32) -> Option<Self> {
        NonZeroU32::new(v).map(CountryIdx)
    }
}

/// The tag of a country.
///
/// A tag is not limited to the classic three uppercase letters. The game makes
/// new tags at runtime with a five character `AAA00` sequence, and script can
/// give a country a longer tag (for example the `SAR_piedmont` formable), so
/// the tag keeps the bytes of the save instead of a fixed size buffer.
#[derive(Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, ArenaDeserialize)]
pub struct CountryTag<'bump>(BStr<'bump>);

impl<'bump> CountryTag<'bump> {
    #[inline]
    pub fn new(bstr: BStr<'bump>) -> Self {
        Self(bstr)
    }

    #[inline]
    pub fn as_bytes(&self) -> &[u8] {
        self.0.as_bytes()
    }

    #[inline]
    pub fn as_str(&self) -> &'bump str {
        self.0.to_str()
    }

    #[inline]
    pub fn to_str(&self) -> &'bump str {
        self.as_str()
    }
}

impl fmt::Debug for CountryTag<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.as_str())
    }
}

impl fmt::Display for CountryTag<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.as_str())
    }
}

#[derive(Debug)]
pub struct Countries<'bump> {
    ids: CountryIndexedVec<'bump, CountryId>,
    /// Whether `ids` ascend, so that a lookup can binary search them.
    ids_ascending: bool,
    tags: CountryIndexedVec<'bump, CountryTag<'bump>>,
    database: CountryIndexedVec<'bump, Option<Country<'bump>>>,
    historical_world_population: &'bump [f64],
}

impl<'bump> Countries<'bump> {
    pub fn get(&self, id: impl Into<CountryId>) -> Option<CountryIdx> {
        self.get_idx(id.into())
    }

    fn get_idx(&self, id: CountryId) -> Option<CountryIdx> {
        // Fast path: check if the country is at the same index as its tag
        let index = id.value() as usize;
        if self.ids.data.get(index).is_some_and(|cid| *cid == id) {
            return Some(CountryIdx::from_index(index));
        }

        // Otherwise the save has dropped countries, so the IDs after the
        // first gap no longer match their index. Saves list the IDs in
        // ascending order, which a binary search can use.
        let index = if self.ids_ascending {
            self.ids.data.binary_search(&id).ok()?
        } else {
            self.ids.iter().rposition(|cid| *cid == id)?
        };
        Some(CountryIdx::from_index(index))
    }

    pub fn get_entry(&self, id: CountryId) -> Option<CountryEntry<'_>> {
        Some(self.index(self.get(id)?))
    }

    pub fn index(&self, idx: CountryIdx) -> CountryEntry<'_> {
        CountryEntry {
            idx,
            countries: self,
        }
    }

    pub fn len(&self) -> usize {
        self.ids.data.len()
    }

    pub fn is_empty(&self) -> bool {
        self.ids.data.is_empty()
    }

    pub fn iter(&self) -> CountriesIter<'_> {
        CountriesIter::new(self)
    }

    pub fn create_index<T: Clone>(&self, initial: T) -> CountryIndexedVecOwned<T> {
        CountryIndexedVecOwned {
            data: vec![initial; self.len()].into_boxed_slice(),
        }
    }

    /// The population of the whole world, one annual sample per year of the
    /// campaign. Empty in a save that does not have the series.
    pub fn historical_world_population(&self) -> &'bump [f64] {
        self.historical_world_population
    }
}

#[derive(Debug, Clone, ArenaDeserialize)]
pub struct CountryEconomy<'bump> {
    #[arena(default)]
    pub income: f64,
    #[arena(default)]
    pub expense: f64,
    #[arena(default)]
    pub monthly_gold: &'bump [f64],
    #[arena(default)]
    pub recent_balance: &'bump [f64],
}

impl<'bump> Default for CountryEconomy<'bump> {
    fn default() -> Self {
        CountryEconomy {
            income: 0.0,
            expense: 0.0,
            monthly_gold: &[],
            recent_balance: &[],
        }
    }
}

/// Who rules a country. The ruler of a union or a fiefdom can belong to another
/// country in the character record, so look up the character from here.
///
/// A country without land can keep an heir or a regent that the character
/// database no longer has.
#[derive(Debug, Clone, Default, ArenaDeserialize)]
pub struct Government<'bump> {
    /// `None` during a regency, except an `expedition_regency`: the ruler is
    /// away but keeps the reign while the regent governs.
    /// [`models::RulerTermManager::open_term`](crate::models::RulerTermManager::open_term)
    /// has the start of the reign.
    pub ruler: Option<CharacterId>,
    /// `None` for most republics and for a ruler without an heir.
    pub heir: Option<CharacterId>,
    /// The kind of the regency that runs now, such as `consort_regency`.
    pub regency: Option<BStr<'bump>>,
    /// The character that governs during a regency.
    #[arena(alias = "active_regent")]
    pub regent: Option<CharacterId>,
    /// The start of the latest regency. The save keeps it after a regency
    /// ends, so check `regency` first.
    #[arena(alias = "start_regency_date")]
    pub regency_start_date: Option<Eu5Date>,
}

/// What a country pays for.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, ArenaDeserialize)]
pub enum MaintenanceKind {
    #[arena(rename = "CourtMaintenance")]
    Court,
    /// Regiments, without mercenaries.
    #[arena(rename = "ArmyMaintenance")]
    Army,
    #[arena(rename = "NavyMaintenance")]
    Navy,
    #[arena(rename = "FortMaintenance")]
    Fort,
    #[arena(rename = "CulturalMaintenance")]
    Cultural,
    #[arena(rename = "DiplomaticMaintenance")]
    Diplomatic,
    #[arena(rename = "FoodMaintenance")]
    Food,
    #[arena(rename = "ColonialMaintenance")]
    Colonial,
    #[arena(rename = "ExplorationMaintenance")]
    Exploration,
    /// Buildings, the sum of [`models::Building::upkeep`](crate::models::Building::upkeep).
    #[arena(rename = "UpkeepMaintenance")]
    Buildings,
    #[arena(other)]
    Other,
}

#[derive(Debug, Clone, ArenaDeserialize)]
pub struct Country<'bump> {
    pub country_name: CountryName<'bump>,
    #[arena(default)]
    pub color: Color,
    /// The coat of arms key this country flies (e.g. `flag=MER`). Used to look
    /// up the pre-rendered flag in the web UI.
    #[arena(default)]
    pub flag: Option<BStr<'bump>>,
    pub capital: Option<LocationId>,
    /// Whether the game made the country during play. The form of its tag does
    /// not tell.
    #[arena(default, alias = "dyn")]
    pub dynamic: bool,
    #[arena(default)]
    pub government: Government<'bump>,
    #[arena(default)]
    pub historical_population: &'bump [f64],
    #[arena(default)]
    pub historical_tax_base: &'bump [f64],
    #[arena(default)]
    pub historical_economical_base: &'bump [f64],
    /// The year of the last sample in the historical arrays.
    pub last_stat_year: Option<i16>,
    #[arena(default)]
    pub previous_tags: &'bump [CountryTag<'bump>],
    #[arena(default)]
    pub economy: CountryEconomy<'bump>,
    #[arena(default)]
    pub great_power_rank: i32,
    #[arena(default)]
    pub great_power_points: f64,
    #[arena(default)]
    pub artists: i32,
    /// Removed in 1.3. Use [`Country::monthly_tax_and_trade_income`].
    pub estimated_monthly_income_trade_and_tax: Option<f64>,
    /// Removed in 1.3.
    pub estimated_monthly_income: Option<f64>,
    #[arena(default)]
    pub last_months_tax_income: f64,
    /// Added in 1.4.
    #[arena(default)]
    pub last_months_tariff_income: f64,
    /// The profit of all trades in a month less their costs, in ducats. It can
    /// be negative. Income has it only when it is positive.
    ///
    /// 0 when the save omits it, which is a country without trade. Some 1.3
    /// saves omit it for every country.
    #[arena(default)]
    pub monthly_trade_balance: f64,
    /// What the country spent in the last closed month by kind, in ducats. A
    /// kind that cost nothing is left out. `economy.expense` also has costs
    /// that no kind covers, such as interest and payments to an overlord.
    ///
    /// Added in 1.4.
    #[arena(default, deserialize_with = "deserialize_pairs_opt")]
    pub last_month_maintenance: Option<&'bump [(MaintenanceKind, f64)]>,
    #[arena(default)]
    pub monthly_trade_value: f64,
    #[arena(default)]
    pub current_tax_base: f64,
    #[arena(default)]
    pub monthly_manpower: f64, // x1000
    #[arena(default)]
    pub monthly_sailors: f64, // x1000
    #[arena(default)]
    pub max_manpower: f64, // x1000
    #[arena(default)]
    pub max_sailors: f64, // x1000
    #[arena(default)]
    pub total_produced: f64,
    /// Goods that the country's raw materials and buildings made last month,
    /// without subsistence (`Base`) goods. Buildings count for their owner,
    /// not the location's. A country that no longer exists keeps its final
    /// record. `None` when the save omits the record.
    #[arena(
        default,
        deserialize_with = "crate::models::market_manager::deserialize_produced_goods_opt"
    )]
    pub last_month_produced: Option<GoodAmounts<'bump>>,
    pub score: CountryScore,
    pub currency_data: CurrencyData,
    pub primary_religion: Option<ReligionId>,
}

/// The year of each sample of a `historical_*` array.
///
/// The samples are annual and the last one is `last_stat_year`, so the first
/// one is the start year of the campaign. The length is not the same for every
/// country: a country that formed late has fewer samples.
pub fn historical_sample_years(
    last_stat_year: i16,
    samples: usize,
) -> impl ExactSizeIterator<Item = i16> {
    let first = last_stat_year - (samples as i16) + 1;
    (0..samples as i16).map(move |i| first + i)
}

impl Country<'_> {
    /// The year of each sample of the historical arrays of this country. All
    /// of the arrays have the same length.
    ///
    /// Empty if the country has no `last_stat_year`.
    pub fn historical_years(&self) -> impl ExactSizeIterator<Item = i16> {
        let Some(last_stat_year) = self.last_stat_year else {
            return historical_sample_years(0, 0);
        };

        historical_sample_years(last_stat_year, self.historical_population.len())
    }

    /// The economic base is defined as the tax base of the country plus the
    /// volume of all its trades
    ///
    /// TODO: factor in sound tolls
    #[inline]
    pub fn economic_base(&self) -> f64 {
        self.current_tax_base + self.monthly_trade_value
    }

    /// The monthly income from tax and trade. Since 1.3, saves do not record
    /// the game's estimate, so this adds up last month's tax, tariffs, and
    /// trade balance in its place.
    #[inline]
    pub fn monthly_tax_and_trade_income(&self) -> f64 {
        self.estimated_monthly_income_trade_and_tax.unwrap_or(
            self.last_months_tax_income
                + self.last_months_tariff_income
                + self.monthly_trade_balance,
        )
    }
}

/// A country name is deceptively complex:
///
/// ```ignore
/// country_name="TEU"
/// ```
///
/// ```ignore
/// country_name={
///    name="CIVILWAR_FACTION_nobles_estate_NAME"
///    adjective="CIVILWAR_FACTION_nobles_estate_ADJECTIVE"
///    base="DNS"
/// }
/// ```
///
/// ```ignore
/// country_name={
///    name="CIVILWAR_FACTION_nobles_estate_NAME"
///    adjective="CIVILWAR_FACTION_nobles_estate_ADJECTIVE"
///    base={
///        name="UNN"
///        override_name="oyama_dynasty"
///        override_adj="oyama_dynasty"
///    }
/// }
/// ```
#[derive(Debug, Clone, PartialEq)]
pub enum CountryName<'bump> {
    Tag(BStr<'bump>),
    Object(CountryNameObject<'bump>),
}

impl<'bump> CountryName<'bump> {
    /// Returns the raw name key: the tag for `Tag` variants, or `obj.name` for objects.
    /// For presentation code use a proper resolver; this is for debug/raw-key access only.
    pub fn name(&self) -> BStr<'bump> {
        match self {
            CountryName::Tag(tag) => *tag,
            CountryName::Object(obj) => obj.name.unwrap_or(BStr::new(&[])),
        }
    }
}

/// The `key` map inside a `country_name` object, e.g. `key={ "Adjective"="YMT_ADJ" }`.
#[derive(Debug, Clone, PartialEq, Default, ArenaDeserialize)]
pub struct CountryNameKeys<'bump> {
    #[arena(default, alias = "Adjective")]
    pub adjective: Option<BStr<'bump>>,
    #[arena(default, alias = "Custom_Name")]
    pub custom_name: Option<BStr<'bump>>,
}

impl<'bump> CountryNameKeys<'bump> {
    pub fn adjective_key(&self) -> Option<BStr<'bump>> {
        self.adjective
    }
}

/// The `bases` map inside a `country_name` object, e.g. `bases={ Base=JAL }`.
///
/// `Base` can also be a full country-name object (e.g. `Base={ name="ASK" override_name=... }`);
/// in that case the inner `name` field is extracted as the base tag.
#[derive(Debug, Clone, PartialEq, Default, ArenaDeserialize)]
pub struct CountryNameBases<'bump> {
    #[arena(default, alias = "Base", deserialize_with = "deserialize_base")]
    pub base: Option<BStr<'bump>>,
}

fn deserialize_base<'de, 'bump, D>(
    deserializer: D,
    allocator: &'bump arena_serde::Arena,
) -> Result<Option<BStr<'bump>>, D::Error>
where
    D: Deserializer<'de>,
{
    Ok(
        match CountryName::deserialize_in_arena(deserializer, allocator)? {
            CountryName::Tag(tag) => Some(tag),
            CountryName::Object(obj) => obj.name,
        },
    )
}

#[derive(Debug, Clone, PartialEq, ArenaDeserialize)]
pub struct CountryNameObject<'bump> {
    /// Absent for placeholder countries (e.g. "Paradox Country" which only has a `key`).
    #[arena(default)]
    pub name: Option<BStr<'bump>>,
    /// Localization key (and any template variables) for the display name.
    #[arena(default, deserialize_with = "deserialize_override")]
    pub override_name: Option<CountryNameOverride<'bump>>,
    /// Localization key (and any template variables) for the adjective form.
    #[arena(default, deserialize_with = "deserialize_override")]
    pub override_adj: Option<CountryNameOverride<'bump>>,
    /// String-keyed localization entries such as `"Adjective"="YMT_ADJ"`.
    #[arena(default)]
    pub key: CountryNameKeys<'bump>,
    /// Base tag substitutions such as `Base=JAL` used by `$ADJ$` templates.
    #[arena(default)]
    pub bases: CountryNameBases<'bump>,
}

/// Loc key plus optional `$VAR$` substitutions for the resolved template.
///
/// The save has a bare string when there are no substitutions.
#[derive(Debug, Clone, PartialEq)]
pub struct CountryNameOverride<'bump> {
    pub key: BStr<'bump>,
    /// The substitutions whose value is a text. The save can also list every
    /// other `$VAR$` that a template may use, without a value.
    pub variables: &'bump [CountryNameVariable<'bump>],
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct CountryNameVariable<'bump> {
    pub key: BStr<'bump>,
    /// A localization key, or a text that needs no localization, such as the
    /// number in `value={ key="0" text=no }`. A value can have substitutions
    /// of its own, which are not kept.
    pub value: BStr<'bump>,
}

/// A block without a `key` names nothing, so it is `None`.
fn deserialize_override<'de, 'bump, D>(
    deserializer: D,
    allocator: &'bump arena_serde::Arena,
) -> Result<Option<CountryNameOverride<'bump>>, D::Error>
where
    D: Deserializer<'de>,
{
    #[derive(ArenaDeserialize)]
    struct OverrideBlock<'bump> {
        key: Option<BStr<'bump>>,
        #[arena(default)]
        variables: &'bump [VariableBlock<'bump>],
    }

    #[derive(Debug, ArenaDeserialize)]
    struct VariableBlock<'bump> {
        key: Option<BStr<'bump>>,
        value: Option<StringOr<'bump, ValueBlock<'bump>>>,
    }

    #[derive(Debug, ArenaDeserialize)]
    struct ValueBlock<'bump> {
        // A value without a key is not a text.
        key: Option<BStr<'bump>>,
    }

    let (key, variables) =
        match StringOr::<OverrideBlock>::deserialize_in_arena(deserializer, allocator)? {
            StringOr::String(key) => (Some(key), &[][..]),
            StringOr::Block(block) => (block.key, block.variables),
        };
    let variables = variables.iter().filter_map(|x| {
        let value = match x.value.as_ref()? {
            StringOr::String(key) => *key,
            StringOr::Block(block) => block.key?,
        };
        Some(CountryNameVariable { key: x.key?, value })
    });
    Ok(key.map(|key| CountryNameOverride {
        key,
        variables: bumpalo::collections::Vec::from_iter_in(variables, allocator).into_bump_slice(),
    }))
}

#[derive(Debug, Clone, ArenaDeserialize)]
pub struct CountryScore {
    pub score_place: Option<i32>,
    #[arena(default)]
    pub score_rating: CountryScoreRating,
    #[arena(default)]
    pub score_rank: CountryScoreRank,
}

#[derive(Debug, Clone, Default, ArenaDeserialize)]
pub struct CountryScoreRating {
    #[arena(default, alias = "ADM")]
    pub adm: f64,
    #[arena(default, alias = "DIP")]
    pub dip: f64,
    #[arena(default, alias = "MIL")]
    pub mil: f64,
}

#[derive(Debug, Clone, Default, ArenaDeserialize)]
pub struct CountryScoreRank {
    #[arena(alias = "ADM")]
    pub adm: f64,
    #[arena(alias = "DIP")]
    pub dip: f64,
    #[arena(alias = "MIL")]
    pub mil: f64,
}

#[derive(Debug, Clone, Default, ArenaDeserialize)]
pub struct CurrencyData {
    #[arena(default)]
    pub manpower: f64,
    #[arena(default)]
    pub gold: f64,
    #[arena(default)]
    pub stability: f64,
    #[arena(default)]
    pub prestige: f64,
    #[arena(default)]
    pub army_tradition: f64,
    #[arena(default)]
    pub navy_tradition: f64,
    #[arena(default)]
    pub government_power: f64,
}

struct CountryDatabaseSeed<'bump> {
    country_ids: &'bump [CountryId],
    allocator: &'bump arena_serde::Arena,
}

impl<'bump> CountryDatabaseSeed<'bump> {
    fn new(country_ids: &'bump [CountryId], allocator: &'bump arena_serde::Arena) -> Self {
        Self {
            country_ids,
            allocator,
        }
    }
}

impl<'bump, 'de> DeserializeSeed<'de> for CountryDatabaseSeed<'bump> {
    type Value = &'bump [Option<Country<'bump>>];

    fn deserialize<D>(self, deserializer: D) -> Result<Self::Value, D::Error>
    where
        D: Deserializer<'de>,
    {
        struct CountryDatabaseVisitor<'bump> {
            country_ids: &'bump [CountryId],
            allocator: &'bump arena_serde::Arena,
        }

        impl<'bump, 'de> serde::de::Visitor<'de> for CountryDatabaseVisitor<'bump> {
            type Value = &'bump [Option<Country<'bump>>];

            fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
                formatter.write_str("a map of country database entries")
            }

            fn visit_map<V>(self, mut map: V) -> Result<Self::Value, V::Error>
            where
                V: serde::de::MapAccess<'de>,
            {
                // Unfortunately, the tag list and the country database are
                // often not in the same order. We have to match them up by ID.
                let id_idxs = self
                    .country_ids
                    .iter()
                    .enumerate()
                    .map(|(idx, cid)| (cid, idx))
                    .collect::<HashMap<_, _>>();

                let mut database = bumpalo::collections::Vec::with_capacity_in(
                    self.country_ids.len(),
                    self.allocator,
                );
                database.resize(self.country_ids.len(), None);
                let mut expected_index = 0;

                while let Some((country_id, country)) = map.next_entry_seed(
                    ArenaSeed::<CountryId>::new(self.allocator),
                    ArenaSeed::<Maybe<Country<'bump>>>::new(self.allocator),
                )? {
                    let country = country.into_value();

                    // There will be entries in the countries database like
                    // "33556688=none" that don't show up in the tags list. We
                    // skip over these entries.
                    if country.is_none() && !id_idxs.contains_key(&country_id) {
                        continue;
                    }

                    if expected_index >= self.country_ids.len() {
                        return Err(serde::de::Error::custom(format!(
                            "unexpected country ID {}: more entries than expected",
                            country_id.value()
                        )));
                    }

                    let expected_id = self.country_ids[expected_index];
                    let index = if country_id == expected_id {
                        expected_index
                    } else if let Some(&idx) = id_idxs.get(&country_id) {
                        idx
                    } else {
                        return Err(serde::de::Error::custom(format!(
                            "unexpected country ID {}: not in expected list",
                            country_id.value()
                        )));
                    };

                    database[index] = country;
                    expected_index += 1;
                }

                if expected_index != self.country_ids.len() {
                    return Err(serde::de::Error::custom(format!(
                        "incomplete country data: expected {} entries, found {}",
                        self.country_ids.len(),
                        expected_index
                    )));
                }

                Ok(database.into_bump_slice())
            }
        }

        deserializer.deserialize_map(CountryDatabaseVisitor {
            country_ids: self.country_ids,
            allocator: self.allocator,
        })
    }
}

struct CountriesVisitor<'bump>(&'bump arena_serde::Arena);
impl<'de, 'bump> serde::de::Visitor<'de> for CountriesVisitor<'bump> {
    type Value = Countries<'bump>;

    fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
        formatter.write_str("a map of country data")
    }

    fn visit_map<V>(self, mut map: V) -> Result<Self::Value, V::Error>
    where
        V: serde::de::MapAccess<'de>,
    {
        let Some(key) = map.next_key::<CountryField>()? else {
            return Err(serde::de::Error::custom("expected countries data"));
        };

        if !matches!(key, CountryField::Tags) {
            return Err(serde::de::Error::custom("expected 'tags' field first"));
        }

        struct TagDataSeed<'bump>(&'bump arena_serde::Arena);

        impl<'bump, 'de> DeserializeSeed<'de> for TagDataSeed<'bump> {
            type Value = (&'bump [CountryId], &'bump [CountryTag<'bump>]);

            fn deserialize<D>(self, deserializer: D) -> Result<Self::Value, D::Error>
            where
                D: Deserializer<'de>,
            {
                struct TagDataVisitor<'bump>(&'bump arena_serde::Arena);

                impl<'bump, 'de> serde::de::Visitor<'de> for TagDataVisitor<'bump> {
                    type Value = (&'bump [CountryId], &'bump [CountryTag<'bump>]);

                    fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
                        formatter.write_str("a map with country IDs and tags")
                    }

                    fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
                    where
                        A: serde::de::MapAccess<'de>,
                    {
                        let mut ids = bumpalo::collections::Vec::new_in(self.0);
                        let mut tags = bumpalo::collections::Vec::new_in(self.0);

                        while let Some(key) = map.next_key::<CountryId>()? {
                            let tag =
                                map.next_value_seed(
                                    arena_serde::ArenaSeed::<CountryTag<'bump>>::new(self.0),
                                )?;
                            ids.push(key);
                            tags.push(tag);
                        }

                        Ok((ids.into_bump_slice(), tags.into_bump_slice()))
                    }
                }

                deserializer.deserialize_map(TagDataVisitor(self.0))
            }
        }

        let tag_data = map.next_value_seed(TagDataSeed(self.0))?;

        let mut world_population: &[f64] = &[];
        loop {
            let Some(key) = map.next_key::<CountryField>()? else {
                return Err(serde::de::Error::custom("expected countries data"));
            };

            match key {
                CountryField::Database => break,
                CountryField::HistoricalWorldPopulation => {
                    world_population =
                        map.next_value_seed(arena_serde::ArenaSeed::<&[f64]>::new(self.0))?;
                }
                _ => {
                    map.next_value::<serde::de::IgnoredAny>()?;
                }
            }
        }

        let database_seed = CountryDatabaseSeed::new(tag_data.0, self.0);
        let database = map.next_value_seed(database_seed)?;

        while map
            .next_entry::<CountryField, serde::de::IgnoredAny>()?
            .is_some()
        {
            // Ignore any other fields
        }

        Ok(Countries {
            ids: CountryIndexedVec { data: tag_data.0 },
            ids_ascending: tag_data.0.is_sorted_by(|a, b| a < b),
            tags: CountryIndexedVec { data: tag_data.1 },
            database: CountryIndexedVec { data: database },
            historical_world_population: world_population,
        })
    }
}

impl<'bump> ArenaDeserialize<'bump> for Countries<'bump> {
    fn deserialize_in_arena<'de, D>(
        deserializer: D,
        allocator: &'bump arena_serde::Arena,
    ) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        deserializer.deserialize_map(CountriesVisitor(allocator))
    }
}

#[derive(Debug, Clone, Copy, Deserialize)]
enum CountryField {
    #[serde(alias = "tags")]
    Tags,
    #[serde(alias = "database")]
    Database,
    #[serde(alias = "historical_world_population")]
    HistoricalWorldPopulation,
    #[serde(other)]
    Other,
}

impl<'bump> ArenaDeserialize<'bump> for CountryName<'bump> {
    fn deserialize_in_arena<'de, D>(
        deserializer: D,
        allocator: &'bump arena_serde::Arena,
    ) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        struct CountryNameVisitor<'bump>(&'bump arena_serde::Arena);
        impl<'de, 'bump> serde::de::Visitor<'de> for CountryNameVisitor<'bump> {
            type Value = CountryName<'bump>;

            fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
                formatter.write_str("a country name")
            }

            fn visit_borrowed_str<E>(self, v: &'de str) -> Result<Self::Value, E>
            where
                E: serde::de::Error,
            {
                self.visit_bytes(v.as_bytes())
            }

            fn visit_str<E>(self, v: &str) -> Result<Self::Value, E>
            where
                E: serde::de::Error,
            {
                self.visit_bytes(v.as_bytes())
            }

            fn visit_string<E>(self, v: String) -> Result<Self::Value, E>
            where
                E: serde::de::Error,
            {
                self.visit_str(&v)
            }

            fn visit_bytes<E>(self, v: &[u8]) -> Result<Self::Value, E>
            where
                E: serde::de::Error,
            {
                Ok(CountryName::Tag(BStr::new(self.0.alloc_slice_copy(v))))
            }

            fn visit_map<A>(self, map: A) -> Result<Self::Value, A::Error>
            where
                A: serde::de::MapAccess<'de>,
            {
                let deser = MapAccessDeserializer::new(map);
                let country = CountryNameObject::deserialize_in_arena(deser, self.0)?;
                Ok(CountryName::Object(country))
            }
        }

        deserializer.deserialize_map(CountryNameVisitor(allocator))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use arena_serde::ArenaDeserialize;
    use jomini::{TextDeserializer, Utf8Encoding, text::de::TextTapeDeserializer};

    #[derive(ArenaDeserialize)]
    struct Wrapper<'bump> {
        country_name: CountryName<'bump>,
    }

    fn deserialize_country_name<'bump>(
        data: &str,
        allocator: &'bump arena_serde::Arena,
    ) -> CountryName<'bump> {
        let deserializer =
            TextTapeDeserializer::from_utf8_slice(data.as_bytes()).expect("valid text data");
        Wrapper::deserialize_in_arena(&deserializer, allocator)
            .expect("country name deserializes")
            .country_name
    }

    fn deserialize_countries<'bump>(
        data: &str,
        allocator: &'bump arena_serde::Arena,
    ) -> Countries<'bump> {
        #[derive(ArenaDeserialize)]
        struct Wrapper<'bump> {
            countries: Countries<'bump>,
        }

        // `Countries` reads its keys as an enum, which the tape deserializer
        // doesn't support.
        let mut deserializer = TextDeserializer::from_slice(data.as_bytes(), Utf8Encoding::new());
        Wrapper::deserialize_in_arena(&mut deserializer, allocator)
            .expect("countries deserialize")
            .countries
    }

    /// Newer saves put `historical_world_population` between `tags` and
    /// `database`, so the visitor must not demand a fixed field order.
    #[test]
    fn countries_with_world_population_between_tags_and_database() {
        let allocator = arena_serde::Arena::new();
        let countries = deserialize_countries(
            r#"countries={
                tags={
                    0=DUMMY
                    3=SWE
                }
                historical_world_population={ 370505.00095 369278.91483 }
                database={
                    0=none
                    3={
                        country_name="SWE"
                        historical_population={ 624.72491 630.38638 }
                        historical_tax_base={ 43.94665 50.88643 }
                        historical_economical_base={ 58.24301 86.7986 }
                        last_stat_year=1346
                        score={ }
                        currency_data={ }
                    }
                }
            }"#,
            &allocator,
        );

        assert_eq!(
            countries.historical_world_population(),
            &[370505.00095, 369278.91483]
        );

        let swe = countries.get_entry(CountryId::new(3)).expect("SWE present");
        let swe = swe.data().expect("SWE has data");
        assert_eq!(swe.historical_economical_base, &[58.24301, 86.7986]);
        assert_eq!(swe.last_stat_year, Some(1346));
        assert_eq!(swe.historical_years().collect::<Vec<_>>(), vec![1345, 1346]);
    }

    /// An older save has no statistic year, so it has no sample years either.
    #[test]
    fn historical_years_without_last_stat_year() {
        let allocator = arena_serde::Arena::new();
        let countries = deserialize_countries(
            r#"countries={
                tags={ 3=SWE }
                database={ 3={
                    country_name="SWE"
                    historical_population={ 1.0 2.0 }
                    score={ }
                    currency_data={ }
                } }
            }"#,
            &allocator,
        );

        let swe = countries.get_entry(CountryId::new(3)).expect("SWE present");
        let swe = swe.data().expect("SWE has data");
        assert!(countries.historical_world_population().is_empty());
        assert_eq!(swe.historical_years().count(), 0);
    }

    /// Once a save drops a country, the IDs after it no longer match their
    /// index, in ascending or in any other order.
    #[test]
    fn lookup_ids_after_a_gap() {
        for ids in [[0, 3, 9, 12], [0, 12, 3, 9]] {
            let tag = |id| match id {
                0 => "DUMMY",
                3 => "SWE",
                9 => "NOR",
                _ => "DAN",
            };
            let tags: Vec<_> = ids.iter().map(|&id| format!("{id}={}", tag(id))).collect();
            let database: Vec<_> = ids.iter().map(|id| format!("{id}=none")).collect();
            let tags = tags.join(" ");
            let data = format!(
                "countries={{ tags={{ {tags} }} database={{ {} }} }}",
                database.join(" ")
            );
            let allocator = arena_serde::Arena::new();
            let countries = deserialize_countries(&data, &allocator);
            for (id, tag) in [(0, "DUMMY"), (3, "SWE"), (9, "NOR"), (12, "DAN")] {
                let idx = countries.get(CountryId::new(id)).expect("a listed ID");
                assert_eq!(countries.index(idx).tag().to_str(), tag, "{tags}");
            }
            for id in [1, 4, 10, 13, u32::MAX] {
                assert_eq!(countries.get(CountryId::new(id)), None, "{tags}");
            }
        }
    }

    #[test]
    fn historical_sample_years_are_annual() {
        assert_eq!(
            historical_sample_years(1346, 3).collect::<Vec<_>>(),
            vec![1344, 1345, 1346]
        );
        assert_eq!(
            historical_sample_years(1346, 1).collect::<Vec<_>>(),
            vec![1346]
        );
        assert_eq!(historical_sample_years(1346, 0).count(), 0);
    }

    #[test]
    fn country_name_tag_string() {
        let allocator = arena_serde::Arena::new();
        let name = deserialize_country_name(r#"country_name="GBR""#, &allocator);
        assert_eq!(name.name().to_str(), "GBR");
    }

    #[test]
    fn country_name_object_with_name_and_adjective_key() {
        // e.g. name="INC" key={ "Adjective"="INC_ADJ" }
        let allocator = arena_serde::Arena::new();
        let name = deserialize_country_name(
            r#"country_name={ name="INC" key={ "Adjective"="INC_ADJ" } }"#,
            &allocator,
        );
        let CountryName::Object(obj) = name else {
            panic!("expected Object")
        };
        assert_eq!(obj.name.unwrap().to_str(), "INC");
        assert_eq!(obj.key.adjective_key().unwrap().to_str(), "INC_ADJ");
        assert!(obj.override_name.is_none());
        assert!(obj.bases.base.is_none());
        assert!(obj.override_adj.is_none());
    }

    #[test]
    fn country_name_object_without_name_is_empty() {
        // "Paradox Country" placeholder: only has a key, no name field
        let allocator = arena_serde::Arena::new();
        let name = deserialize_country_name(
            r#"country_name={ key={ "Custom_Name"="Paradox Country" } }"#,
            &allocator,
        );
        let CountryName::Object(obj) = name else {
            panic!("expected Object")
        };
        assert!(obj.name.is_none());
        assert_eq!(obj.key.custom_name.unwrap().to_str(), "Paradox Country");
    }

    #[test]
    fn country_name_object_with_plain_override() {
        // e.g. name="KOU" override_name="saitama" override_adj="saitama"
        let allocator = arena_serde::Arena::new();
        let name = deserialize_country_name(
            r#"country_name={ name="KOU" override_name="saitama" override_adj="saitama" }"#,
            &allocator,
        );
        let CountryName::Object(obj) = name else {
            panic!("expected Object")
        };
        let on = obj.override_name.unwrap();
        let oa = obj.override_adj.unwrap();
        assert_eq!(on.key.to_str(), "saitama");
        assert!(on.variables.is_empty());
        assert_eq!(oa.key.to_str(), "saitama");
        assert!(oa.variables.is_empty());
    }

    #[test]
    fn country_name_object_with_override_and_adjective_key() {
        // e.g. name="YMT" override_name="kyoto" override_adj="kyoto" key={ "Adjective"="YMT_ADJ" }
        let allocator = arena_serde::Arena::new();
        let name = deserialize_country_name(
            r#"country_name={ name="YMT" override_name="kyoto" override_adj="kyoto" key={ "Adjective"="YMT_ADJ" } }"#,
            &allocator,
        );
        let CountryName::Object(obj) = name else {
            panic!("expected Object")
        };
        assert_eq!(obj.name.unwrap().to_str(), "YMT");
        assert_eq!(obj.override_name.unwrap().key.to_str(), "kyoto");
        assert_eq!(obj.override_adj.unwrap().key.to_str(), "kyoto");
        assert_eq!(obj.key.adjective_key().unwrap().to_str(), "YMT_ADJ");
    }

    #[test]
    fn country_name_object_with_bases() {
        // e.g. name="CIVILWAR_FACTION_nobles_estate_NAME" key={ "Adjective"="..." } bases={ Base=HKK }
        let allocator = arena_serde::Arena::new();
        let name = deserialize_country_name(
            r#"country_name={ name="CIVILWAR_FACTION_nobles_estate_NAME" key={ "Adjective"="CIVILWAR_FACTION_nobles_estate_ADJECTIVE" } bases={ Base=HKK } }"#,
            &allocator,
        );
        let CountryName::Object(obj) = name else {
            panic!("expected Object")
        };
        assert_eq!(
            obj.name.unwrap().to_str(),
            "CIVILWAR_FACTION_nobles_estate_NAME"
        );
        assert_eq!(
            obj.key.adjective_key().unwrap().to_str(),
            "CIVILWAR_FACTION_nobles_estate_ADJECTIVE"
        );
        assert_eq!(obj.bases.base.unwrap().to_str(), "HKK");
    }

    #[test]
    fn country_name_horde_pretender_full_shape() {
        // Verbatim shape from the EU5 save horde civil war pretender entry.
        let allocator = arena_serde::Arena::new();
        let name = deserialize_country_name(
            r#"country_name={
                name="horde_civil_war_pretender_country"
                key={
                    "Adjective"="horde_civil_war_pretender_country_adjective"
                }
                bases={
                    Base=TIM
                }
            }"#,
            &allocator,
        );
        let CountryName::Object(obj) = name else {
            panic!("expected Object")
        };
        assert_eq!(
            obj.name.unwrap().to_str(),
            "horde_civil_war_pretender_country"
        );
        assert_eq!(
            obj.key.adjective_key().unwrap().to_str(),
            "horde_civil_war_pretender_country_adjective"
        );
        assert_eq!(obj.bases.base.unwrap().to_str(), "TIM");
    }

    #[test]
    fn country_name_object_with_structured_override_extracts_key() {
        // e.g. override_name={ key="game_dynasty_name_struct_notooltip" variables={...} }
        let allocator = arena_serde::Arena::new();
        let name = deserialize_country_name(
            r#"country_name={ name="CLR" override_name={ key="game_dynasty_name_struct_notooltip" variables={ { key="PREFIX" value="x" } } } }"#,
            &allocator,
        );
        let CountryName::Object(obj) = name else {
            panic!("expected Object")
        };
        let on = obj.override_name.unwrap();
        assert_eq!(on.key.to_str(), "game_dynasty_name_struct_notooltip");
        assert_eq!(on.variables.len(), 1);
        assert_eq!(on.variables[0].key.to_str(), "PREFIX");
        assert_eq!(on.variables[0].value.to_str(), "x");
    }

    #[test]
    fn country_name_object_with_structured_override_multiple_variables() {
        let allocator = arena_serde::Arena::new();
        let name = deserialize_country_name(
            r#"country_name={ name="CLR" override_name={ key="game_dynasty_name_struct_notooltip" variables={ { key="PREFIX" value="a" } { key="SUFFIX" value="b" } } } }"#,
            &allocator,
        );
        let CountryName::Object(obj) = name else {
            panic!("expected Object")
        };
        let on = obj.override_name.unwrap();
        assert_eq!(on.variables.len(), 2);
        assert_eq!(on.variables[1].key.to_str(), "SUFFIX");
        assert_eq!(on.variables[1].value.to_str(), "b");
    }

    #[test]
    fn country_name_override_without_keys() {
        let allocator = arena_serde::Arena::new();
        let name = deserialize_country_name(
            r#"country_name={
                name="CLR"
                override_name={ }
                override_adj={ key="ADJ_KEY" variables={ { value="a" } { key="ADJ" value="b" } } }
            }"#,
            &allocator,
        );
        let CountryName::Object(obj) = name else {
            panic!("expected Object")
        };
        assert_eq!(obj.name.unwrap().to_str(), "CLR");
        assert_eq!(obj.override_name, None);
        let adj = obj.override_adj.unwrap();
        assert_eq!(adj.key.to_str(), "ADJ_KEY");
        assert_eq!(adj.variables.len(), 1);
        assert_eq!(adj.variables[0].key.to_str(), "ADJ");
    }

    #[test]
    fn country_name_object_with_base_object() {
        // bases.Base can be a nested CountryNameObject rather than a simple tag string,
        // as seen in civil war faction countries in EU5 saves.
        let allocator = arena_serde::Arena::new();
        let name = deserialize_country_name(
            r#"country_name={
                name="CIVILWAR_FACTION_clergy_estate_NAME"
                key={
                    "Adjective"="CIVILWAR_FACTION_clergy_estate_ADJECTIVE"
                }
                bases={
                    Base={
                        name="ASK"
                        override_name="toshima_kanto"
                        override_adj="toshima_kanto"
                        key={
                            "Adjective"="ASK_ADJ"
                        }
                    }
                }
            }"#,
            &allocator,
        );
        let CountryName::Object(obj) = name else {
            panic!("expected Object")
        };
        assert_eq!(
            obj.name.unwrap().to_str(),
            "CIVILWAR_FACTION_clergy_estate_NAME"
        );
        assert_eq!(obj.bases.base.unwrap().to_str(), "ASK");
    }
}

#[derive(Debug)]
pub struct CountriesIter<'a> {
    index: usize,
    countries: &'a Countries<'a>,
}

impl<'a> CountriesIter<'a> {
    pub fn new(countries: &'a Countries<'a>) -> Self {
        CountriesIter {
            index: 0,
            countries,
        }
    }
}

impl<'a> Iterator for CountriesIter<'a> {
    type Item = CountryEntry<'a>;

    fn next(&mut self) -> Option<Self::Item> {
        if self.index < self.countries.ids.data.len() {
            let result = CountryEntry {
                idx: CountryIdx::from_index(self.index),
                countries: self.countries,
            };
            self.index += 1;
            Some(result)
        } else {
            None
        }
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        let len = self.countries.ids.data.len() - self.index;
        (len, Some(len))
    }
}

#[derive(Debug)]
pub struct CountryEntry<'a> {
    idx: CountryIdx,
    countries: &'a Countries<'a>,
}

impl<'a> CountryEntry<'a> {
    #[inline]
    pub fn idx(&self) -> CountryIdx {
        self.idx
    }

    #[inline]
    pub fn id(&self) -> CountryId {
        self.countries.ids[self.idx]
    }

    #[inline]
    pub fn tag(&self) -> CountryTag<'a> {
        self.countries.tags[self.idx]
    }

    #[inline]
    pub fn data(&self) -> Option<&'a Country<'a>> {
        self.countries.database[self.idx].as_ref()
    }
}

#[derive(Debug, PartialEq)]
pub struct CountryIndexedVec<'bump, T> {
    data: &'bump [T],
}

impl<'bump, T> CountryIndexedVec<'bump, T> {
    pub fn iter(&self) -> std::slice::Iter<'_, T> {
        self.data.iter()
    }
}

impl<'bump, T> Index<CountryIdx> for CountryIndexedVec<'bump, T> {
    type Output = T;

    #[inline]
    fn index(&self, index: CountryIdx) -> &Self::Output {
        &self.data[index.index()]
    }
}

#[derive(Debug, PartialEq)]
pub struct CountryIndexedVecOwned<T> {
    data: Box<[T]>,
}

impl<T> CountryIndexedVecOwned<T> {
    pub fn iter(&self) -> std::slice::Iter<'_, T> {
        self.data.iter()
    }
}

impl<T> Index<CountryIdx> for CountryIndexedVecOwned<T> {
    type Output = T;

    #[inline]
    fn index(&self, index: CountryIdx) -> &Self::Output {
        &self.data[index.index()]
    }
}

impl<T> IndexMut<CountryIdx> for CountryIndexedVecOwned<T> {
    #[inline]
    fn index_mut(&mut self, index: CountryIdx) -> &mut Self::Output {
        &mut self.data[index.index()]
    }
}

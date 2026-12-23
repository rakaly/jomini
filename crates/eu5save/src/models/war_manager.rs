use crate::{
    Eu5Date,
    models::{
        BStr, CountryId, CountryName, LocationId, SlotDatabase,
        de::{StringOr, collect_pairs},
    },
};
use arena_serde::ArenaDeserialize;
use serde::{Deserialize, de};
use std::fmt;

#[derive(Debug, PartialEq, ArenaDeserialize)]
pub struct WarManager<'bump> {
    pub database: WarDatabase<'bump>,
}

pub type WarDatabase<'bump> = SlotDatabase<'bump, WarId, War<'bump>>;

#[derive(
    Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, Deserialize, Default, ArenaDeserialize,
)]
#[serde(transparent)]
pub struct WarId(u32);

impl WarId {
    #[inline]
    pub fn new(id: u32) -> Self {
        WarId(id)
    }

    #[inline]
    pub fn value(self) -> u32 {
        self.0
    }
}

impl From<WarId> for u32 {
    fn from(id: WarId) -> Self {
        id.0
    }
}

/// A war that goes on, or one that ended within the last year.
///
/// The save drops most wars when they end. The ended ones that it keeps are
/// mostly civil wars.
#[derive(Debug, ArenaDeserialize, PartialEq)]
pub struct War<'bump> {
    #[arena(default, alias = "war_name", deserialize_with = "deserialize_war_name")]
    pub name: Option<WarName<'bump>>,
    pub start_date: Eu5Date,
    /// `None` while the war goes on.
    pub end_date: Option<Eu5Date>,
    /// The country that started the war. It leads the attackers.
    pub original_attacker: Option<CountryId>,
    /// The country that was attacked, one of `original_defenders`. Not
    /// recorded in 1.0.
    pub original_attacker_target: Option<CountryId>,
    #[arena(default)]
    pub original_defenders: &'bump [CountryId],
    /// The countries that were called into the war, also those that declined
    /// or left. A country that no longer exists can be missing.
    #[arena(default, alias = "all")]
    pub participants: &'bump [WarParticipant<'bump>],
    /// The losses of all attackers. Use this and not the sum over
    /// `participants`, which lacks the countries that no longer exist.
    ///
    /// `None` in 1.0.
    #[arena(default, deserialize_with = "deserialize_losses")]
    pub attacker_losses: Option<&'bump [WarLoss]>,
    #[arena(default, deserialize_with = "deserialize_losses")]
    pub defender_losses: Option<&'bump [WarLoss]>,
    /// The war score at the end of the last quarter of the war, -100 to 100.
    /// Above 0 the attackers are ahead. The save does not have the score of
    /// today.
    ///
    /// `None` when the save omits it: for a score of 0, and for a war without
    /// a full quarter.
    #[arena(alias = "last_warscore_quarter")]
    pub last_quarter_score: Option<f64>,
    /// The finished battles, oldest first.
    #[arena(duplicated, alias = "battle")]
    pub battles: &'bump [Battle<'bump>],
}

/// The parts of the name of a war, which the game puts together from a
/// template.
#[derive(Debug, PartialEq)]
pub struct WarName<'bump> {
    /// The localization key of the template, such as `NORMAL_WAR_NAME`.
    /// A war with a name of its own, such as `SCALIGER_WAR_NAME`, has no other
    /// part.
    pub template: BStr<'bump>,
    /// 1 for the first war with this name.
    pub ordinal: Option<u32>,
    /// The names that fill in the template. `second` is `None` for a template
    /// with one name, such as `CIVIL_WAR_NAME`.
    pub first: Option<CountryName<'bump>>,
    pub second: Option<CountryName<'bump>>,
}

/// A block without a template is `None`.
fn deserialize_war_name<'de, 'bump, D>(
    deserializer: D,
    allocator: &'bump arena_serde::Arena,
) -> Result<Option<WarName<'bump>>, D::Error>
where
    D: de::Deserializer<'de>,
{
    #[derive(ArenaDeserialize)]
    struct WarNameRaw<'bump> {
        name: Option<BStr<'bump>>,
        ordinal: Option<u32>,
        #[arena(default)]
        bases: Bases<'bump>,
        // 1.0 has the names here and not in `bases`.
        first: Option<CountryName<'bump>>,
        second: Option<CountryName<'bump>>,
    }

    #[derive(Default, ArenaDeserialize)]
    struct Bases<'bump> {
        #[arena(alias = "First")]
        first: Option<CountryName<'bump>>,
        #[arena(alias = "Second")]
        second: Option<CountryName<'bump>>,
    }

    // Scripted wars at the start of a campaign have only a key.
    Ok(
        match StringOr::<WarNameRaw>::deserialize_in_arena(deserializer, allocator)? {
            StringOr::String(template) => Some(WarName {
                template,
                ordinal: None,
                first: None,
                second: None,
            }),
            StringOr::Block(raw) => raw.name.map(|template| WarName {
                template,
                ordinal: raw.ordinal,
                first: raw.bases.first.or(raw.first),
                second: raw.bases.second.or(raw.second),
            }),
        },
    )
}

#[derive(Debug, PartialEq)]
pub struct WarParticipant<'bump> {
    pub country: CountryId,
    pub status: WarParticipantStatus,
    /// Oldest first. A country that left and joined again has one entry for
    /// each time, and its losses are the sum over them.
    pub history: &'bump [WarParticipation<'bump>],
}

impl<'bump> ArenaDeserialize<'bump> for WarParticipant<'bump> {
    fn deserialize_in_arena<'de, D>(
        deserializer: D,
        allocator: &'bump arena_serde::Arena,
    ) -> Result<Self, D::Error>
    where
        D: de::Deserializer<'de>,
    {
        #[derive(ArenaDeserialize)]
        struct WarParticipantRaw<'bump> {
            country: CountryId,
            status: WarParticipantStatus,
            #[arena(default)]
            all_history: &'bump [WarParticipation<'bump>],
            // 1.0 has one block in place of the list.
            history: Option<&'bump WarParticipation<'bump>>,
        }

        let raw = WarParticipantRaw::deserialize_in_arena(deserializer, allocator)?;
        Ok(WarParticipant {
            country: raw.country,
            status: raw.status,
            history: raw.history.map_or(raw.all_history, std::slice::from_ref),
        })
    }
}

impl WarParticipant<'_> {
    /// The side that the country is or was last on, or was called to.
    pub fn side(&self) -> Option<WarSide> {
        self.history.last()?.request.as_ref()?.side
    }
}

#[derive(Debug, Clone, Copy, ArenaDeserialize, PartialEq, Eq)]
pub enum WarParticipantStatus {
    Active,
    Left,
    /// Did not answer the call, so it never fought.
    Declined,
    #[arena(other)]
    Other,
}

#[derive(Debug, Clone, Copy, ArenaDeserialize, PartialEq, Eq)]
pub enum WarSide {
    Attacker,
    Defender,
    #[arena(other)]
    Other,
}

#[derive(Debug, ArenaDeserialize, PartialEq)]
pub struct WarParticipation<'bump> {
    /// How the country was called into the war.
    pub request: Option<WarRequest>,
    /// `None` when the country declined.
    pub joined: Option<WarJoined<'bump>>,
    /// `None` while the country is in the war.
    pub left: Option<WarLeft>,
}

#[derive(Debug, ArenaDeserialize, PartialEq)]
pub struct WarRequest {
    pub side: Option<WarSide>,
}

#[derive(Debug, ArenaDeserialize, PartialEq)]
pub struct WarJoined<'bump> {
    pub date: Option<Eu5Date>,
    /// `None` in 1.0.
    #[arena(default, deserialize_with = "deserialize_losses")]
    pub losses: Option<&'bump [WarLoss]>,
}

#[derive(Debug, ArenaDeserialize, PartialEq)]
pub struct WarLeft {
    pub date: Option<Eu5Date>,
}

/// What was lost of one kind of unit from one cause.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct WarLoss {
    pub unit: WarUnitKind,
    pub cause: WarLossCause,
    /// Whole men, or ships when [`WarUnitKind::is_ship`].
    pub amount: i32,
}

#[derive(Debug, Clone, Copy, ArenaDeserialize, PartialEq, Eq, Hash)]
#[arena(rename_all = "snake_case")]
pub enum WarUnitKind {
    ArmyLightInfantry,
    ArmyHeavyInfantry,
    ArmyLightCavalry,
    ArmyHeavyCavalry,
    ArmyArtillery,
    ArmyAuxiliary,
    NavyGalley,
    NavyLightShip,
    NavyHeavyShip,
    NavyTransport,
    #[arena(other)]
    Other,
}

impl WarUnitKind {
    pub fn is_ship(self) -> bool {
        matches!(
            self,
            WarUnitKind::NavyGalley
                | WarUnitKind::NavyLightShip
                | WarUnitKind::NavyHeavyShip
                | WarUnitKind::NavyTransport
        )
    }
}

#[derive(Debug, Clone, Copy, ArenaDeserialize, PartialEq, Eq, Hash)]
pub enum WarLossCause {
    Battle,
    Attrition,
    Capture,
    #[arena(other)]
    Other,
}

#[derive(Debug, ArenaDeserialize, PartialEq)]
pub struct Battle<'bump> {
    /// A location on land or a sea zone.
    pub location: LocationId,
    /// The last day of the battle.
    pub date: Eu5Date,
    // The save has only `no`, for a battle at sea, and since 1.2.
    is_land: Option<Flag>,
    /// The side that attacked in the battle. It can be the defending side of
    /// the war, see [`Battle::attacker_side`].
    #[arena(default)]
    pub attacker: BattleSide<'bump>,
    #[arena(default)]
    pub defender: BattleSide<'bump>,
    #[arena(alias = "result")]
    attacker_won: Option<Flag>,
    war_attacker_win: Option<Flag>,
}

impl Battle<'_> {
    /// Whether the battle was at sea. `None` in 1.0, which does not record it.
    pub fn is_naval(&self) -> Option<bool> {
        match self.is_land {
            Some(Flag(is_land)) => is_land.map(|x| !x),
            // Without the flag it was on land, but only since 1.2.
            None => (self.attacker.total.0.len() == UNIT_KINDS).then_some(false),
        }
    }

    /// The side of the war that won the battle.
    pub fn winner(&self) -> Option<WarSide> {
        Some(if self.war_attacker_win?.0? {
            WarSide::Attacker
        } else {
            WarSide::Defender
        })
    }

    /// The side of the war that `attacker` fought for.
    pub fn attacker_side(&self) -> Option<WarSide> {
        Some(if self.attacker_won?.0? == self.war_attacker_win?.0? {
            WarSide::Attacker
        } else {
            WarSide::Defender
        })
    }
}

#[derive(Debug, Default, ArenaDeserialize, PartialEq)]
pub struct BattleSide<'bump> {
    /// What the side brought to the battle.
    #[arena(default)]
    pub total: BattleUnits<'bump>,
    /// What was killed or sunk, without captures.
    #[arena(default)]
    pub losses: BattleUnits<'bump>,
}

/// Amounts by kind of unit, first the regiments in thousands of men and then
/// the ships.
#[derive(Debug, Default, Clone, Copy, ArenaDeserialize, PartialEq)]
pub struct BattleUnits<'bump>(&'bump [f64]);

/// The kinds of unit in a battle since 1.2, of which four are ships. 1.0 has
/// eight, of which three are ships.
const UNIT_KINDS: usize = 10;

impl BattleUnits<'_> {
    /// `None` when the save has other kinds of unit than those known.
    fn split(&self) -> Option<(&[f64], &[f64])> {
        match self.0.len() {
            UNIT_KINDS => Some(self.0.split_at(6)),
            8 => Some(self.0.split_at(5)),
            _ => None,
        }
    }

    /// Whole men in regiments, as [`WarLoss::amount`]. The save has parts of a
    /// man, so this is rounded.
    pub fn men(&self) -> Option<i32> {
        let thousands: f64 = self.split()?.0.iter().sum();
        // The save has five decimals. Without this step, 0.5005 thousand is a
        // little less than 500.5 men.
        let hundredths = (thousands * 100_000.0).round();
        Some((hundredths / 100.0).round() as i32)
    }

    /// The number of ships. 1.0 counts the losses in parts of a ship too.
    pub fn ships(&self) -> Option<f64> {
        Some(self.split()?.1.iter().sum())
    }
}

/// `None` for a value that is neither yes nor no.
#[derive(Debug, Clone, Copy, PartialEq)]
struct Flag(Option<bool>);

impl<'bump> ArenaDeserialize<'bump> for Flag {
    fn deserialize_in_arena<'de, D>(
        deserializer: D,
        _allocator: &'bump arena_serde::Arena,
    ) -> Result<Self, D::Error>
    where
        D: de::Deserializer<'de>,
    {
        struct FlagVisitor;

        impl de::Visitor<'_> for FlagVisitor {
            type Value = Flag;

            fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
                formatter.write_str("yes or no")
            }

            fn visit_bool<E>(self, v: bool) -> Result<Self::Value, E> {
                Ok(Flag(Some(v)))
            }

            // Binary saves have these flags as text.
            fn visit_str<E>(self, v: &str) -> Result<Self::Value, E> {
                Ok(Flag(match v {
                    "yes" => Some(true),
                    "no" => Some(false),
                    _ => None,
                }))
            }

            fn visit_i64<E>(self, _v: i64) -> Result<Self::Value, E> {
                Ok(Flag(None))
            }

            fn visit_u64<E>(self, _v: u64) -> Result<Self::Value, E> {
                Ok(Flag(None))
            }

            fn visit_f64<E>(self, _v: f64) -> Result<Self::Value, E> {
                Ok(Flag(None))
            }
        }

        deserializer.deserialize_str(FlagVisitor)
    }
}

/// Reads `{ losses={ army_artillery={ Battle=10 Attrition=2 } } }`. The 1.0
/// layout has no unit names, and is `None`.
fn deserialize_losses<'de, 'bump, D>(
    deserializer: D,
    allocator: &'bump arena_serde::Arena,
) -> Result<Option<&'bump [WarLoss]>, D::Error>
where
    D: de::Deserializer<'de>,
{
    #[derive(ArenaDeserialize)]
    struct Losses {
        losses: Option<LossMap<WarUnitKind, LossMap<WarLossCause, i32>>>,
    }

    struct LossMap<K, V>(Vec<(K, V)>);

    impl<'bump, K, V> ArenaDeserialize<'bump> for LossMap<K, V>
    where
        K: ArenaDeserialize<'bump> + 'bump,
        V: ArenaDeserialize<'bump> + 'bump,
    {
        fn deserialize_in_arena<'de, D>(
            deserializer: D,
            allocator: &'bump arena_serde::Arena,
        ) -> Result<Self, D::Error>
        where
            D: de::Deserializer<'de>,
        {
            collect_pairs(deserializer, allocator).map(LossMap)
        }
    }

    let Some(units) = Losses::deserialize_in_arena(deserializer, allocator)?.losses else {
        return Ok(None);
    };
    let losses: Vec<_> = units
        .0
        .iter()
        .flat_map(|(unit, causes)| {
            causes.0.iter().map(|&(cause, amount)| WarLoss {
                unit: *unit,
                cause,
                amount,
            })
        })
        .collect();
    Ok(Some(allocator.alloc_slice_copy(&losses)))
}

#[cfg(test)]
mod tests {
    use super::*;
    use jomini::{TextDeserializer, Utf8Encoding};

    fn parse<'bump>(war: &str, arena: &'bump arena_serde::Arena) -> War<'bump> {
        let data = format!("start_date=1453.12.7 {war}");
        let mut deserializer = TextDeserializer::from_slice(data.as_bytes(), Utf8Encoding::new());
        War::deserialize_in_arena(&mut deserializer, arena).unwrap()
    }

    #[test]
    fn name_of_a_civil_war() {
        let arena = arena_serde::Arena::new();
        let war = parse(
            r#"war_name={
                name="CIVIL_WAR_NAME"
                ordinal=2
                override_adj={ key="ADJ_KEY" variables={ { key="ADJ" value="TIM_ADJ" } } }
                bases={ First={
                        name="pretender"
                        override_adj={
                            key="ADJ_KEY"
                            variables={
                                { key="ADJ" value="TIM_ADJ" }
                                { key="ORDER" }
                                { key="COUNTRY" value={ type=ctry identity=7 } }
                                { key="NUM" value={ key="0" text=no variables={ { key="X" } } } }
                            }
                        }
                        bases={ Base={ name="TIM" } }
                    } }
            }"#,
            &arena,
        );
        let name = war.name.unwrap();
        assert_eq!(name.template.to_str(), "CIVIL_WAR_NAME");
        assert_eq!(name.ordinal, Some(2));
        assert_eq!(name.second, None);
        let Some(CountryName::Object(first)) = &name.first else {
            panic!("expected a name with parts")
        };
        assert_eq!(first.name.unwrap().to_str(), "pretender");
        assert_eq!(first.bases.base.unwrap().to_str(), "TIM");
        let variables = first.override_adj.as_ref().unwrap().variables.iter();
        let variables: Vec<_> = variables
            .map(|x| (x.key.to_str(), x.value.to_str()))
            .collect();
        assert_eq!(variables, [("ADJ", "TIM_ADJ"), ("NUM", "0")]);
    }

    /// 1.0 has the names outside of `bases`. A scripted war has only a key.
    #[test]
    fn names_of_other_layouts() {
        let arena = arena_serde::Arena::new();
        let war = parse(
            r#"war_name={ name="NORMAL_WAR_NAME" first={ name="PUN" } second={ name="KSH" } }"#,
            &arena,
        );
        let name = war.name.unwrap();
        assert_eq!(name.first.unwrap().name().to_str(), "PUN");
        assert_eq!(name.second.unwrap().name().to_str(), "KSH");
        let name = parse(r#"war_name="SCALIGER_WAR_NAME""#, &arena).name;
        assert_eq!(name.unwrap().template.to_str(), "SCALIGER_WAR_NAME");
        assert_eq!(parse("war_name={ }", &arena).name, None);
    }

    #[test]
    fn participants_and_their_losses() {
        let arena = arena_serde::Arena::new();
        let war = parse(
            r#"all={
                {
                    country=2032
                    all_history={ {
                            request={ reason=Instigator side=Attacker }
                            joined={
                                date=1453.12.7
                                losses={ losses={
                                        army_light_infantry={ Battle=1436 Attrition=216 }
                                        navy_galley={ Capture=2 }
                                    } }
                            }
                            left={ date=1454.2.1 reason={ reason=PeacedOut } }
                        } }
                    status=Left
                }
                {
                    country=2034
                    all_history={ {
                            request={ side=Defender }
                            refused={ date=1453.12.7 }
                        } }
                    status=Declined
                }
            }
            defender_losses={ losses={ } }"#,
            &arena,
        );
        assert_eq!(war.attacker_losses, None);
        assert_eq!(war.defender_losses, Some(&[][..]));

        let [attacker, declined] = war.participants else {
            panic!("expected two participants")
        };
        assert_eq!(attacker.side(), Some(WarSide::Attacker));
        let history = &attacker.history[0];
        let left = history.left.as_ref().unwrap();
        assert_eq!(left.date, Eu5Date::from_ymd_opt(1454, 2, 1));
        let loss = |unit, cause, amount| WarLoss {
            unit,
            cause,
            amount,
        };
        assert_eq!(
            history.joined.as_ref().unwrap().losses.unwrap(),
            [
                loss(WarUnitKind::ArmyLightInfantry, WarLossCause::Battle, 1436),
                loss(WarUnitKind::ArmyLightInfantry, WarLossCause::Attrition, 216),
                loss(WarUnitKind::NavyGalley, WarLossCause::Capture, 2),
            ]
        );
        assert_eq!(declined.status, WarParticipantStatus::Declined);
        assert_eq!(declined.side(), Some(WarSide::Defender));
        assert_eq!(declined.history[0].joined, None);
    }

    /// 1.0 has one block of history, and losses without names of units.
    #[test]
    fn participant_of_1_0() {
        let arena = arena_serde::Arena::new();
        let war = parse(
            r#"all={ {
                    country=2308
                    history={
                        request={ side="Attacker" }
                        joined={ losses={ members={ { "Battle"=186065 } { } } } }
                    }
                    status="Active"
                } }"#,
            &arena,
        );
        let participant = &war.participants[0];
        assert_eq!(participant.side(), Some(WarSide::Attacker));
        assert_eq!(participant.history[0].joined.as_ref().unwrap().losses, None);
    }

    /// The defending side of the war attacked at sea, and lost.
    #[test]
    fn battles() {
        let arena = arena_serde::Arena::new();
        let war = parse(
            r#"battle={
                location=6597
                date=1454.3.10
                result=no
                attacker={ losses={ 0 0 0 0 0 0 1 0 2 0 } total={ 0 0 0 0 0 0 3 0 2 0 } }
                defender={ losses={ 0 0 0 0 0 0 0 0 0 0 } total={ 0 0 0 0 0 0 9 0 0 0 } }
                war_attacker_win=yes
                is_land=no
            }
            battle={
                location=1
                date=1454.4.1
                attacker={
                    losses={ 0.5005 0 0 0 0 0 0 0 0 0 }
                    total={ 1.436 0.216 0 0 0 1 0 0 0 0 }
                }
            }"#,
            &arena,
        );
        let [sea, land] = war.battles else {
            panic!("expected two battles")
        };
        assert_eq!(sea.is_naval(), Some(true));
        assert_eq!(sea.winner(), Some(WarSide::Attacker));
        assert_eq!(sea.attacker_side(), Some(WarSide::Defender));
        assert_eq!(sea.attacker.total.ships(), Some(5.0));
        assert_eq!(sea.attacker.losses.ships(), Some(3.0));
        assert_eq!(sea.attacker.losses.men(), Some(0));

        assert_eq!(land.is_naval(), Some(false));
        assert_eq!(land.winner(), None);
        assert_eq!(land.attacker.total.men(), Some(2652));
        assert_eq!(land.attacker.losses.men(), Some(501));
        assert_eq!(land.attacker.losses.ships(), Some(0.0));
    }

    /// 1.0 has eight kinds of unit and does not tell where a battle was. A
    /// number of kinds or a flag that no version has gives nothing.
    #[test]
    fn unknown_facts_of_a_battle() {
        let arena = arena_serde::Arena::new();
        let war = parse(
            r#"battle={ location=1 date=1454.3.10 attacker={ total={ 1 1 1 1 1 2 2 2 } } }
            battle={
                location=1
                date=1454.3.10
                result=yes
                attacker={ total={ 1 1 1 1 1 1 1 1 1 1 1 } }
                war_attacker_win=draw
                is_land=2
            }"#,
            &arena,
        );
        let [old, unknown] = war.battles else {
            panic!("expected two battles")
        };
        assert_eq!(old.is_naval(), None);
        assert_eq!(old.attacker.total.men(), Some(5000));
        assert_eq!(old.attacker.total.ships(), Some(6.0));
        assert_eq!(old.attacker.losses.men(), None);

        assert_eq!(unknown.is_naval(), None);
        assert_eq!(unknown.attacker.total.men(), None);
        assert_eq!(unknown.attacker.total.ships(), None);
        assert_eq!(unknown.winner(), None);
        assert_eq!(unknown.attacker_side(), None);
    }
}

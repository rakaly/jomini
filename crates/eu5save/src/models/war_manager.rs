use crate::{
    Eu5Date,
    models::{
        BStr, CountryId, CountryName, LocationId,
        de::{Maybe, deserialize_pairs},
    },
};
use arena_serde::{ArenaDeserialize, ArenaSeed};
use serde::{Deserialize, de};
use std::fmt;

#[derive(Debug, PartialEq, ArenaDeserialize)]
pub struct WarManager<'bump> {
    #[arena(deserialize_with = "deserialize_wars")]
    pub database: WarDatabase<'bump>,
}

impl<'bump> WarManager<'bump> {}

#[derive(Debug, PartialEq)]
pub struct WarDatabase<'bump> {
    ids: &'bump [WarId],
    values: &'bump [Option<War<'bump>>],
}

impl<'bump> WarDatabase<'bump> {
    /// Returns an iterator over all wars in the database
    pub fn iter(&self) -> impl Iterator<Item = &War<'bump>> {
        self.values.iter().filter_map(|x| x.as_ref())
    }

    pub fn iter_with_id(&self) -> impl Iterator<Item = (WarId, &War<'bump>)> {
        self.ids
            .iter()
            .zip(self.values)
            .filter_map(|(&id, war)| Some((id, war.as_ref()?)))
    }
}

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

/// A war that goes on, or one that ended within the last year.
///
/// The save drops most wars when they end. The ended ones that it keeps are
/// mostly civil wars.
#[derive(Debug, ArenaDeserialize, PartialEq)]
pub struct War<'bump> {
    #[arena(alias = "war_name")]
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

impl<'bump> ArenaDeserialize<'bump> for WarName<'bump> {
    fn deserialize_in_arena<'de, D>(
        deserializer: D,
        allocator: &'bump arena_serde::Arena,
    ) -> Result<Self, D::Error>
    where
        D: de::Deserializer<'de>,
    {
        #[derive(ArenaDeserialize)]
        struct WarNameRaw<'bump> {
            name: BStr<'bump>,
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

        struct WarNameVisitor<'bump>(&'bump arena_serde::Arena);

        impl<'de, 'bump> de::Visitor<'de> for WarNameVisitor<'bump> {
            type Value = WarName<'bump>;

            fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
                formatter.write_str("a war name")
            }

            // Scripted wars at the start of a campaign have only a key.
            fn visit_str<E>(self, v: &str) -> Result<Self::Value, E> {
                Ok(WarName {
                    template: BStr::new(self.0.alloc_slice_copy(v.as_bytes())),
                    ordinal: None,
                    first: None,
                    second: None,
                })
            }

            fn visit_map<A>(self, map: A) -> Result<Self::Value, A::Error>
            where
                A: de::MapAccess<'de>,
            {
                let deserializer = de::value::MapAccessDeserializer::new(map);
                let raw = WarNameRaw::deserialize_in_arena(deserializer, self.0)?;
                Ok(WarName {
                    template: raw.name,
                    ordinal: raw.ordinal,
                    first: raw.bases.first.or(raw.first),
                    second: raw.bases.second.or(raw.second),
                })
            }
        }

        deserializer.deserialize_map(WarNameVisitor(allocator))
    }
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
    /// The save records only `false`, for a battle at sea, and since 1.2.
    #[arena(default, deserialize_with = "deserialize_yes_no")]
    pub is_land: Option<bool>,
    /// The side that attacked in the battle. It can be the defending side of
    /// the war, see [`Battle::attacker_side`].
    #[arena(default)]
    pub attacker: BattleSide<'bump>,
    #[arena(default)]
    pub defender: BattleSide<'bump>,
    #[arena(default, alias = "result", deserialize_with = "deserialize_yes_no")]
    attacker_won: Option<bool>,
    #[arena(default, deserialize_with = "deserialize_yes_no")]
    war_attacker_win: Option<bool>,
}

impl Battle<'_> {
    /// The side of the war that won the battle.
    pub fn winner(&self) -> Option<WarSide> {
        Some(if self.war_attacker_win? {
            WarSide::Attacker
        } else {
            WarSide::Defender
        })
    }

    /// The side of the war that `attacker` fought for.
    pub fn attacker_side(&self) -> Option<WarSide> {
        Some(if self.attacker_won? == self.war_attacker_win? {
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

/// Amounts by kind of unit, first the regiments and then the ships.
#[derive(Debug, Default, Clone, Copy, ArenaDeserialize, PartialEq)]
pub struct BattleUnits<'bump>(&'bump [f64]);

impl BattleUnits<'_> {
    /// Since 1.2, six kinds of regiment and four of ship. 1.0 has five and
    /// three.
    fn split(&self) -> (&[f64], &[f64]) {
        let regiments = if self.0.len() == 8 { 5 } else { 6 };
        self.0.split_at(regiments.min(self.0.len()))
    }

    /// Thousands of men in regiments.
    pub fn men(&self) -> f64 {
        self.split().0.iter().sum()
    }

    /// The number of ships.
    pub fn ships(&self) -> f64 {
        self.split().1.iter().sum()
    }
}

/// Reads a flag that binary saves hold as the text `yes` or `no`.
fn deserialize_yes_no<'de, D>(
    deserializer: D,
    _allocator: &arena_serde::Arena,
) -> Result<Option<bool>, D::Error>
where
    D: de::Deserializer<'de>,
{
    struct YesNoVisitor;

    impl de::Visitor<'_> for YesNoVisitor {
        type Value = bool;

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("yes or no")
        }

        fn visit_bool<E>(self, v: bool) -> Result<Self::Value, E> {
            Ok(v)
        }

        fn visit_str<E>(self, v: &str) -> Result<Self::Value, E> {
            Ok(v == "yes")
        }
    }

    deserializer.deserialize_str(YesNoVisitor).map(Some)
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
    struct Losses<'bump> {
        losses: Option<LossList<'bump>>,
    }

    struct LossList<'bump>(&'bump [WarLoss]);

    impl<'bump> ArenaDeserialize<'bump> for LossList<'bump> {
        fn deserialize_in_arena<'de, D>(
            deserializer: D,
            allocator: &'bump arena_serde::Arena,
        ) -> Result<Self, D::Error>
        where
            D: de::Deserializer<'de>,
        {
            let units: &[(WarUnitKind, LossCauses)] = deserialize_pairs(deserializer, allocator)?;
            let losses: Vec<_> = units
                .iter()
                .flat_map(|(unit, causes)| {
                    causes.0.iter().map(|&(cause, amount)| WarLoss {
                        unit: *unit,
                        cause,
                        amount,
                    })
                })
                .collect();
            Ok(LossList(allocator.alloc_slice_copy(&losses)))
        }
    }

    #[derive(Debug)]
    struct LossCauses<'bump>(&'bump [(WarLossCause, i32)]);

    impl<'bump> ArenaDeserialize<'bump> for LossCauses<'bump> {
        fn deserialize_in_arena<'de, D>(
            deserializer: D,
            allocator: &'bump arena_serde::Arena,
        ) -> Result<Self, D::Error>
        where
            D: de::Deserializer<'de>,
        {
            deserialize_pairs(deserializer, allocator).map(LossCauses)
        }
    }

    let raw = Losses::deserialize_in_arena(deserializer, allocator)?;
    Ok(raw.losses.map(|x| x.0))
}

#[inline]
fn deserialize_wars<'de, 'bump, D>(
    deserializer: D,
    allocator: &'bump arena_serde::Arena,
) -> Result<WarDatabase<'bump>, D::Error>
where
    D: serde::Deserializer<'de>,
{
    struct WarVisitor<'bump>(&'bump arena_serde::Arena);

    impl<'de, 'bump> de::Visitor<'de> for WarVisitor<'bump> {
        type Value = WarDatabase<'bump>;

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("a map containing war entries")
        }

        fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
        where
            A: de::MapAccess<'de>,
        {
            let mut war_ids = bumpalo::collections::Vec::with_capacity_in(128, self.0);
            let mut war_values = bumpalo::collections::Vec::with_capacity_in(128, self.0);
            while let Some((key, value)) = map.next_entry_seed(
                ArenaSeed::new(self.0),
                ArenaSeed::<Maybe<War<'bump>>>::new(self.0),
            )? {
                war_ids.push(key);
                war_values.push(value.into_value());
            }

            let ids = war_ids.into_bump_slice();
            let values = war_values.into_bump_slice();
            Ok(WarDatabase { ids, values })
        }
    }

    deserializer.deserialize_map(WarVisitor(allocator))
}

#[cfg(test)]
mod tests {
    use super::*;
    use jomini::{TextDeserializer, Utf8Encoding};

    fn deserialize<'bump>(data: &str, arena: &'bump arena_serde::Arena) -> WarManager<'bump> {
        let mut deserializer = TextDeserializer::from_slice(data.as_bytes(), Utf8Encoding::new());
        WarManager::deserialize_in_arena(&mut deserializer, arena).unwrap()
    }

    /// The layout since 1.2, with a country that declined and a battle at sea
    /// that the defending side of the war started.
    #[test]
    fn war_of_1_3() {
        let arena = arena_serde::Arena::new();
        let manager = deserialize(
            r#"database={ 1=none 721420292={
                all={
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
                original_attacker=2032
                war_name={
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
                                    { key="NUM" value={ key="0" text=no } }
                                }
                            }
                            bases={ Base={ name="TIM" } }
                        } }
                }
                start_date=1453.12.7
                defender_losses={ losses={ } }
                last_warscore_quarter=-12
                battle={
                    location=6597
                    date=1454.3.10
                    result=no
                    attacker={ losses={ 0 0 0 0 0 0 1 0 2 0 } total={ 0 0 0 0 0 0 3 0 2 0 } }
                    defender={ losses={ 0 0 0 0 0 0.5 0 0 0 0 } }
                    war_attacker_win=yes
                    is_land=no
                }
            } }"#,
            &arena,
        );

        let (id, war) = manager.database.iter_with_id().next().unwrap();
        assert_eq!(id, WarId::new(721420292));
        assert_eq!(war.last_quarter_score, Some(-12.0));
        assert_eq!(war.attacker_losses, None);
        assert_eq!(war.defender_losses, Some(&[][..]));
        let name = war.name.as_ref().unwrap();
        assert_eq!(name.template.to_str(), "CIVIL_WAR_NAME");
        let Some(CountryName::Object(first)) = &name.first else {
            panic!("expected a name with parts")
        };
        assert_eq!(first.name.unwrap().to_str(), "pretender");
        assert_eq!(first.bases.base.unwrap().to_str(), "TIM");
        let variables = first.override_adj.as_ref().unwrap().variables;
        let variables: Vec<_> = variables
            .iter()
            .map(|x| (x.key.to_str(), x.value.to_str()))
            .collect();
        assert_eq!(variables, [("ADJ", "TIM_ADJ"), ("NUM", "0")]);
        assert_eq!(name.second, None);

        let [attacker, declined] = war.participants else {
            panic!("expected two participants")
        };
        assert_eq!(attacker.side(), Some(WarSide::Attacker));
        assert_eq!(
            attacker.history[0].left.as_ref().unwrap().date,
            Eu5Date::from_ymd_opt(1454, 2, 1)
        );
        let losses = attacker.history[0].joined.as_ref().unwrap().losses;
        let losses: Vec<_> = losses
            .unwrap()
            .iter()
            .map(|x| (x.unit.is_ship(), x.cause, x.amount))
            .collect();
        assert_eq!(
            losses,
            [
                (false, WarLossCause::Battle, 1436),
                (false, WarLossCause::Attrition, 216),
                (true, WarLossCause::Capture, 2),
            ]
        );
        assert_eq!(declined.status, WarParticipantStatus::Declined);
        assert_eq!(declined.side(), Some(WarSide::Defender));
        assert_eq!(declined.history[0].joined, None);

        let battle = &war.battles[0];
        assert_eq!(battle.is_land, Some(false));
        assert_eq!(battle.winner(), Some(WarSide::Attacker));
        assert_eq!(battle.attacker_side(), Some(WarSide::Defender));
        assert_eq!(battle.attacker.losses.ships(), 3.0);
        assert_eq!(battle.attacker.losses.men(), 0.0);
        assert_eq!(battle.defender.losses.men(), 0.5);
    }

    /// 1.0 has one block of history, the names outside of `bases`, and losses
    /// without names of units. A scripted war has only a key as its name.
    #[test]
    fn wars_of_1_0() {
        let arena = arena_serde::Arena::new();
        let manager = deserialize(
            r#"database={
                1={
                    all={ {
                            country=2308
                            history={
                                request={ side="Attacker" }
                                joined={ losses={ members={ { "Battle"=186065 } { } } } }
                            }
                            status="Active"
                        } }
                    war_name={ name="NORMAL_WAR_NAME" first={ name="PUN" } second={ name="KSH" } }
                    start_date=1835.2.6
                    battle={
                        location=14285
                        date=1835.3.11
                        attacker={ total={ 1 1 1 1 1 2 2 2 } }
                    }
                }
                2={ war_name="SCALIGER_WAR_NAME" start_date=1336.1.1 }
            }"#,
            &arena,
        );

        let wars: Vec<_> = manager.database.iter().collect();
        let participant = &wars[0].participants[0];
        assert_eq!(participant.side(), Some(WarSide::Attacker));
        assert_eq!(participant.history[0].joined.as_ref().unwrap().losses, None);
        let second = wars[0].name.as_ref().unwrap().second.as_ref().unwrap();
        assert_eq!(second.name().to_str(), "KSH");
        assert_eq!(wars[0].battles[0].attacker.total.men(), 5.0);
        assert_eq!(wars[0].battles[0].attacker.total.ships(), 6.0);
        assert_eq!(wars[0].battles[0].winner(), None);
        let name = wars[1].name.as_ref().unwrap();
        assert_eq!(name.template.to_str(), "SCALIGER_WAR_NAME");
    }
}

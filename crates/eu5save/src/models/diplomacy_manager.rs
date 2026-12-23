use crate::Eu5Date;
use crate::models::countries::CountryId;
use serde::de;
use serde::{Deserialize, Deserializer};
use std::{fmt, marker::PhantomData};

/// The relations of countries. A relation without two countries is left out,
/// but no save seen has one.
#[derive(Debug, PartialEq)]
pub struct DiplomacyManager<'bump> {
    dependencies: &'bump [DiplomacyDependency],
    entries: &'bump [CountryDiplomacy<'bump>],
    mutual_relations: &'bump [DiplomaticRelation],
    one_way_relations: &'bump [DiplomaticRelation],
    royal_marriages: &'bump [RoyalMarriage],
    annexations: &'bump [Annexation],
}

impl<'bump> DiplomacyManager<'bump> {
    pub fn dependencies(&self) -> impl ExactSizeIterator<Item = &DiplomacyDependency> + '_ {
        self.dependencies.iter()
    }

    pub fn entries(&self) -> impl ExactSizeIterator<Item = &CountryDiplomacy<'bump>> + '_ {
        self.entries.iter()
    }

    /// The scripted relations without a direction, such as an alliance. Each
    /// one is listed once.
    pub fn mutual_relations(&self) -> impl ExactSizeIterator<Item = &DiplomaticRelation> + '_ {
        self.mutual_relations.iter()
    }

    /// The scripted relations from one country to another, such as a
    /// guarantee.
    pub fn one_way_relations(&self) -> impl ExactSizeIterator<Item = &DiplomaticRelation> + '_ {
        self.one_way_relations.iter()
    }

    /// The royal marriages. Many of them involve a country without land.
    pub fn royal_marriages(&self) -> impl ExactSizeIterator<Item = &RoyalMarriage> + '_ {
        self.royal_marriages.iter()
    }

    /// The subjects that are being annexed.
    pub fn annexations(&self) -> impl ExactSizeIterator<Item = &Annexation> + '_ {
        self.annexations.iter()
    }
}

fn deserialize_diplomacy_manager<'de, 'bump, D>(
    deserializer: D,
    allocator: &'bump arena_serde::Arena,
) -> Result<DiplomacyManager<'bump>, D::Error>
where
    D: serde::Deserializer<'de>,
{
    #[derive(Debug, PartialEq, Clone, Copy)]
    enum DiplomacyManagerField {
        Int(u32),
        Dependency,
        MutualRelation,
        OneWayRelation,
        RoyalMarriage,
        Annex,
        Other,
    }

    struct DiplomacyManagerFieldVisitor;

    impl<'de> de::Visitor<'de> for DiplomacyManagerFieldVisitor {
        type Value = DiplomacyManagerField;

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("an integer or a dependency")
        }

        fn visit_i32<E>(self, v: i32) -> Result<Self::Value, E>
        where
            E: de::Error,
        {
            Ok(DiplomacyManagerField::Int(v as u32))
        }

        fn visit_u32<E>(self, v: u32) -> Result<Self::Value, E>
        where
            E: de::Error,
        {
            Ok(DiplomacyManagerField::Int(v))
        }

        fn visit_str<E>(self, v: &str) -> Result<Self::Value, E>
        where
            E: de::Error,
        {
            Ok(match v {
                "dependency" => DiplomacyManagerField::Dependency,
                "scripted_mutual" => DiplomacyManagerField::MutualRelation,
                "scripted_oneway" => DiplomacyManagerField::OneWayRelation,
                "royal_marriage" => DiplomacyManagerField::RoyalMarriage,
                "annex" => DiplomacyManagerField::Annex,
                _ => v
                    .parse()
                    .map_or(DiplomacyManagerField::Other, DiplomacyManagerField::Int),
            })
        }
    }

    impl<'de> Deserialize<'de> for DiplomacyManagerField {
        fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
        where
            D: serde::Deserializer<'de>,
        {
            deserializer.deserialize_any(DiplomacyManagerFieldVisitor)
        }
    }

    struct DiplomacyManagerVisitor<'a>(&'a arena_serde::Arena);

    impl<'de, 'a> de::Visitor<'de> for DiplomacyManagerVisitor<'a> {
        type Value = DiplomacyManager<'a>;

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("a diplomacy manager with dependencies")
        }

        fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
        where
            A: de::MapAccess<'de>,
        {
            let mut dependencies = bumpalo::collections::Vec::new_in(self.0);
            let mut country_diplomacy = bumpalo::collections::Vec::new_in(self.0);
            let mut mutual_relations = bumpalo::collections::Vec::new_in(self.0);
            let mut one_way_relations = bumpalo::collections::Vec::new_in(self.0);
            let mut royal_marriages = bumpalo::collections::Vec::new_in(self.0);
            let mut annexations = bumpalo::collections::Vec::new_in(self.0);

            while let Some(key) = map.next_key()? {
                match key {
                    DiplomacyManagerField::Int(country) => {
                        let raw = map.next_value::<CountryDiplomacyRaw>()?;
                        let rivals =
                            raw.rivals_2
                                .list
                                .into_iter()
                                .chain(raw.rivals.into_iter().map(|country| Rival {
                                    country,
                                    date: None,
                                }));
                        country_diplomacy.push(CountryDiplomacy {
                            country: CountryId::new(country),
                            liberty_desire: raw.liberty_desire,
                            rivals: bumpalo::collections::Vec::from_iter_in(rivals, self.0)
                                .into_bump_slice(),
                        });
                    }
                    DiplomacyManagerField::Dependency => {
                        let dependency =
                            map.next_value_seed(
                                arena_serde::ArenaSeed::<DiplomacyDependency>::new(self.0),
                            )?;
                        dependencies.push(dependency);
                    }
                    DiplomacyManagerField::MutualRelation => {
                        mutual_relations.push(map.next_value()?);
                    }
                    DiplomacyManagerField::OneWayRelation => {
                        one_way_relations.push(map.next_value()?);
                    }
                    DiplomacyManagerField::RoyalMarriage => {
                        royal_marriages.push(map.next_value()?);
                    }
                    DiplomacyManagerField::Annex => annexations.push(map.next_value()?),
                    DiplomacyManagerField::Other => {
                        map.next_value::<de::IgnoredAny>()?;
                    }
                }
            }

            let known = |first: CountryId, second: CountryId| {
                first.real_id().is_some() && second.real_id().is_some()
            };
            dependencies.retain(|x: &DiplomacyDependency| known(x.first, x.second));
            mutual_relations.retain(|x: &DiplomaticRelation| known(x.first, x.second));
            one_way_relations.retain(|x: &DiplomaticRelation| known(x.first, x.second));
            royal_marriages.retain(|x: &RoyalMarriage| known(x.first, x.second));
            annexations.retain(|x: &Annexation| known(x.overlord, x.subject));

            Ok(DiplomacyManager {
                dependencies: dependencies.into_bump_slice(),
                entries: country_diplomacy.into_bump_slice(),
                mutual_relations: mutual_relations.into_bump_slice(),
                one_way_relations: one_way_relations.into_bump_slice(),
                royal_marriages: royal_marriages.into_bump_slice(),
                annexations: annexations.into_bump_slice(),
            })
        }
    }

    deserializer.deserialize_map(DiplomacyManagerVisitor(allocator))
}

impl<'bump> arena_serde::ArenaDeserialize<'bump> for DiplomacyManager<'bump> {
    fn deserialize_in_arena<'de, D>(
        deserializer: D,
        allocator: &'bump arena_serde::Arena,
    ) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        deserialize_diplomacy_manager(deserializer, allocator)
    }
}

#[derive(Debug, PartialEq)]
pub struct CountryDiplomacy<'bump> {
    pub country: CountryId,
    pub liberty_desire: Option<f64>,
    /// The countries that this one chose as its rivals. They need not have
    /// chosen it in turn.
    pub rivals: &'bump [Rival],
}

#[derive(Debug, Clone, Copy, PartialEq, Deserialize)]
pub struct Rival {
    pub country: CountryId,
    /// Since when it is a rival. Not recorded in 1.0.
    pub date: Option<Eu5Date>,
}

#[derive(Debug, Deserialize)]
struct CountryDiplomacyRaw {
    liberty_desire: Option<f64>,
    #[serde(default)]
    rivals_2: RivalList,
    /// The rivals in 1.0.
    #[serde(default)]
    rivals: Vec<CountryId>,
}

#[derive(Debug, Default, Deserialize)]
struct RivalList {
    #[serde(default)]
    list: Vec<Rival>,
}

/// A scripted relation of two countries.
#[derive(Debug, Clone, Copy, PartialEq, Deserialize)]
#[serde(from = "DiplomaticRelationRaw")]
pub struct DiplomaticRelation {
    pub first: CountryId,
    pub second: CountryId,
    pub start_date: Option<Eu5Date>,
    pub kind: DiplomaticRelationKind,
}

impl From<DiplomaticRelationRaw> for DiplomaticRelation {
    fn from(raw: DiplomaticRelationRaw) -> Self {
        DiplomaticRelation {
            first: raw.first,
            second: raw.second,
            start_date: raw.start_date,
            kind: raw
                .kind
                .or(raw.named_targets)
                .unwrap_or(DiplomaticRelationKind::Other),
        }
    }
}

#[derive(Debug, PartialEq, Clone, Copy, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum DiplomaticRelationKind {
    /// A mutual relation.
    Alliance,
    /// A one-way relation. It is likely that `first` guarantees `second`, but no other record in
    /// the save proves the direction.
    Guarantee,
    #[serde(other)]
    Other,
}

#[derive(Debug, Deserialize)]
struct DiplomaticRelationRaw {
    #[serde(default)]
    first: CountryId,
    #[serde(default)]
    second: CountryId,
    start_date: Option<Eu5Date>,
    /// The kind in 1.0.
    #[serde(rename = "type")]
    kind: Option<DiplomaticRelationKind>,
    #[serde(default, deserialize_with = "deserialize_named_targets")]
    named_targets: Option<DiplomaticRelationKind>,
}

/// A marriage between the courts of two countries. It has no direction. Two
/// countries can have more than one.
#[derive(Debug, Clone, Copy, PartialEq, Deserialize)]
pub struct RoyalMarriage {
    #[serde(default)]
    pub first: CountryId,
    #[serde(default)]
    pub second: CountryId,
    pub start_date: Option<Eu5Date>,
}

#[derive(Debug, Clone, Copy, PartialEq, Deserialize)]
pub struct Annexation {
    #[serde(default, rename = "first")]
    pub overlord: CountryId,
    #[serde(default, rename = "second")]
    pub subject: CountryId,
    pub start_date: Option<Eu5Date>,
    /// The points so far. This is not a percentage, and the save does not have
    /// the points that the annexation needs.
    pub progress: Option<f64>,
    /// The points added each month. `None` when the annexation makes no
    /// progress.
    pub monthly: Option<f64>,
}

#[derive(Debug, PartialEq)]
pub struct DiplomacyDependency {
    pub first: CountryId,
    pub second: CountryId,
    pub start_date: Option<Eu5Date>,
    pub subject_type: DiplomacySubjectType,
}

impl<'bump> arena_serde::ArenaDeserialize<'bump> for DiplomacyDependency {
    fn deserialize_in_arena<'de, D>(
        deserializer: D,
        _allocator: &'bump arena_serde::Arena,
    ) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        let raw = DiplomacyDependencyRaw::deserialize(deserializer)?;
        Ok(Self::from_raw(raw))
    }
}

impl<'de> Deserialize<'de> for DiplomacyDependency {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        let raw = DiplomacyDependencyRaw::deserialize(deserializer)?;
        Ok(Self::from_raw(raw))
    }
}

impl DiplomacyDependency {
    fn from_raw(raw: DiplomacyDependencyRaw) -> Self {
        DiplomacyDependency {
            first: raw.first,
            second: raw.second,
            start_date: raw.start_date,
            subject_type: raw
                .subject_type
                .or(raw.named_targets)
                .unwrap_or(DiplomacySubjectType::Other),
        }
    }
}

#[derive(Debug, Deserialize)]
struct DiplomacyDependencyRaw {
    #[serde(default)]
    first: CountryId,
    #[serde(default)]
    second: CountryId,
    start_date: Option<Eu5Date>,
    subject_type: Option<DiplomacySubjectType>,
    #[serde(default, deserialize_with = "deserialize_named_targets")]
    named_targets: Option<DiplomacySubjectType>,
}

/// A kind of relation that `named_targets` names under a flag of its own.
trait NamedKind {
    const FLAG: NamedTargetFlag;
}

impl NamedKind for DiplomaticRelationKind {
    const FLAG: NamedTargetFlag = NamedTargetFlag::ScriptedRelationType;
}

impl NamedKind for DiplomacySubjectType {
    const FLAG: NamedTargetFlag = NamedTargetFlag::SubjectType;
}

/// Reads the target that names the kind of the relation.
fn deserialize_named_targets<'de, D, T>(deserializer: D) -> Result<Option<T>, D::Error>
where
    D: Deserializer<'de>,
    T: Deserialize<'de> + NamedKind,
{
    struct NamedTargetsVisitor<T>(PhantomData<T>);

    impl<'de, T: Deserialize<'de> + NamedKind> de::Visitor<'de> for NamedTargetsVisitor<T> {
        type Value = Option<T>;

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("named targets")
        }

        fn visit_seq<A>(self, mut seq: A) -> Result<Self::Value, A::Error>
        where
            A: de::SeqAccess<'de>,
        {
            let mut kind = None;

            while let Some(target) = seq.next_element::<NamedTarget<T>>()? {
                if kind.is_none() && target.flag == Some(T::FLAG) {
                    kind = target.target.and_then(|target| target.object);
                }
            }

            Ok(kind)
        }
    }

    deserializer.deserialize_seq(NamedTargetsVisitor(PhantomData))
}

#[derive(Debug, Deserialize)]
struct NamedTarget<T> {
    flag: Option<NamedTargetFlag>,
    target: Option<NamedTargetValue<T>>,
}

#[derive(Debug, Deserialize, PartialEq)]
#[serde(rename_all = "snake_case")]
enum NamedTargetFlag {
    SubjectType,
    ScriptedRelationType,
    #[serde(other)]
    Other,
}

#[derive(Debug, Deserialize)]
struct NamedTargetValue<T> {
    object: Option<T>,
}

#[derive(Debug, PartialEq, Clone, Copy, Deserialize, arena_serde::ArenaDeserialize)]
#[serde(rename_all = "snake_case")]
pub enum DiplomacySubjectType {
    Dominion,
    Fiefdom,
    Vassal,
    Tributary,
    HanseaticMember,
    Samanta,
    Appanage,
    Tusi,
    March,
    MahaSamanta,
    ColonialNation,
    Conquistador,
    TradeCompany,
    Secessionists,
    StateBank,
    Pronoia,
    FamilialGovernor,
    ImperialFreeCity,
    #[serde(other)]
    Other,
}

#[cfg(test)]
mod tests {
    use super::*;
    use arena_serde::ArenaDeserialize;
    use jomini::text::de::TextTapeDeserializer;

    fn deserialize_manager<'bump>(
        data: &str,
        allocator: &'bump arena_serde::Arena,
    ) -> DiplomacyManager<'bump> {
        let deserializer =
            TextTapeDeserializer::from_utf8_slice(data.as_bytes()).expect("valid text data");

        DiplomacyManager::deserialize_in_arena(&deserializer, allocator)
            .expect("diplomacy manager deserializes")
    }

    fn assert_vassal_dependency(data: &str) {
        let allocator = arena_serde::Arena::new();
        let manager = deserialize_manager(data, &allocator);
        let dependencies: Vec<_> = manager.dependencies().collect();

        assert_eq!(dependencies.len(), 1);
        assert_eq!(dependencies[0].first, CountryId::new(314));
        assert_eq!(dependencies[0].second, CountryId::new(339));
        assert_eq!(dependencies[0].subject_type, DiplomacySubjectType::Vassal);
    }

    #[test]
    fn diplomacy_dependency_deserializes_direct_subject_type() {
        assert_vassal_dependency(
            r#"
dependency={
    first=314
    second=339
    subject_type=vassal
}
"#,
        );
    }

    #[test]
    fn diplomacy_dependency_deserializes_named_target_subject_type() {
        assert_vassal_dependency(
            r#"
dependency={
    first=314
    second=339
    named_targets={ {
            flag="subject_type"
            target={
                type=subject_type
                object=vassal
            }
        } }
}
"#,
        );
    }

    #[test]
    fn diplomacy_dependency_unknown_subject_type_deserializes_to_other() {
        let allocator = arena_serde::Arena::new();
        let manager = deserialize_manager(
            r#"
dependency={
    first=314
    second=339
    named_targets={ {
            flag="subject_type"
            target={
                type=subject_type
                object=unknown_future_type
            }
        } }
}
"#,
            &allocator,
        );
        let dependencies: Vec<_> = manager.dependencies().collect();
        assert_eq!(dependencies.len(), 1);
        assert_eq!(dependencies[0].subject_type, DiplomacySubjectType::Other);
    }

    #[test]
    fn diplomacy_dependency_deserializes_colonial_nation_subject_type() {
        let allocator = arena_serde::Arena::new();
        let manager = deserialize_manager(
            r#"
dependency={
    first=283
    second=83888446
    named_targets={ {
            flag="subject_type"
            target={
                type=subject_type
                object=colonial_nation
            }
        } }
    start_date=1445.1.1
}
"#,
            &allocator,
        );
        let dependencies: Vec<_> = manager.dependencies().collect();
        assert_eq!(dependencies.len(), 1);
        assert_eq!(
            dependencies[0].subject_type,
            DiplomacySubjectType::ColonialNation
        );
    }

    #[test]
    fn diplomacy_dependency_with_null_identity_falls_back_to_other() {
        // Some dependencies have identity=18446744073709551615 (null sentinel) instead of
        // object=<type>, leaving subject_type unresolvable — should fall back to Other.
        let allocator = arena_serde::Arena::new();
        let manager = deserialize_manager(
            r#"
dependency={
    first=283
    second=1898
    named_targets={ {
            flag="subject_type"
            target={
                type=subject_type
                identity=18446744073709551615
            }
        } }
    start_date=1572.2.2
}
"#,
            &allocator,
        );
        let dependencies: Vec<_> = manager.dependencies().collect();
        assert_eq!(dependencies.len(), 1);
        assert_eq!(dependencies[0].subject_type, DiplomacySubjectType::Other);
    }

    #[test]
    fn diplomacy_manager_deserializes_country_liberty_desire() {
        let allocator = arena_serde::Arena::new();
        let manager = deserialize_manager(
            r#"
0={
    diplomats=2.5
}
3={
    diplomats=1.1
    liberty_desire=17
    rivals_2={
        list={
            {
                country=1773
                date=1337.4.2
            }
        }
    }
}
4={
    diplomats=0.7
    liberty_desire=70.5
}
dependency={
    first=314
    second=339
    subject_type=vassal
}
"#,
            &allocator,
        );

        let country_diplomacy: Vec<_> = manager.entries().collect();
        let dependencies: Vec<_> = manager.dependencies().collect();

        assert_eq!(country_diplomacy.len(), 3);
        assert_eq!(country_diplomacy[0].country, CountryId::new(0));
        assert_eq!(country_diplomacy[0].liberty_desire, None);
        assert_eq!(country_diplomacy[1].country, CountryId::new(3));
        assert_eq!(country_diplomacy[1].liberty_desire, Some(17.0));
        assert_eq!(country_diplomacy[2].country, CountryId::new(4));
        assert_eq!(country_diplomacy[2].liberty_desire, Some(70.5));
        assert_eq!(dependencies.len(), 1);
        assert_eq!(dependencies[0].first, CountryId::new(314));
        assert_eq!(dependencies[0].second, CountryId::new(339));
        assert_eq!(dependencies[0].subject_type, DiplomacySubjectType::Vassal);
    }

    /// 1.0 names the kind of a relation and the rivals in another way than
    /// later versions.
    #[test]
    fn relations_and_rivals_of_each_layout() {
        let allocator = arena_serde::Arena::new();
        let manager = deserialize_manager(
            r#"
3={ rivals={ 4 1947 } enemies={ 5 } }
4={ rivals_2={ list={ { country=1773 date=1337.4.2 } } } }
scripted_mutual={ first=1710 second=1733 start_date=1537.9.29 type="alliance" }
scripted_oneway={
    first=7
    second=8
    named_targets={ {
            flag=subject_type
            target={ type=subject_type object=vassal }
        } {
            flag=scripted_relation_type
            target={ type=relation_type object=guarantee }
        } }
}
scripted_oneway={
    first=7
    second=9
    named_targets={ {
            flag=scripted_relation_type
            target={ type=relation_type object=guarantee_vassal_independence }
        } }
}
"#,
            &allocator,
        );

        let rivals: Vec<_> = manager.entries().map(|x| x.rivals).collect();
        let rival = |id, date| Rival {
            country: CountryId::new(id),
            date,
        };
        assert_eq!(rivals[0], [rival(4, None), rival(1947, None)]);
        assert_eq!(rivals[1], [rival(1773, Eu5Date::from_ymd_opt(1337, 4, 2))]);
        let mutual: Vec<_> = manager.mutual_relations().collect();
        assert_eq!(
            mutual,
            [&DiplomaticRelation {
                first: CountryId::new(1710),
                second: CountryId::new(1733),
                start_date: Eu5Date::from_ymd_opt(1537, 9, 29),
                kind: DiplomaticRelationKind::Alliance,
            }]
        );
        let one_way: Vec<_> = manager
            .one_way_relations()
            .map(|x| (x.second.value(), x.kind))
            .collect();
        assert_eq!(
            one_way,
            [
                (8, DiplomaticRelationKind::Guarantee),
                (9, DiplomaticRelationKind::Other),
            ]
        );
    }

    #[test]
    fn relation_without_two_countries_is_left_out() {
        let allocator = arena_serde::Arena::new();
        let manager = deserialize_manager(
            r#"
scripted_mutual={ first=1 type=alliance }
scripted_oneway={ second=1 type=guarantee }
royal_marriage={ first=1 }
royal_marriage={ first=1 second=2 }
annex={ second=1 progress=3 }
dependency={ first=1 subject_type=vassal }
"#,
            &allocator,
        );
        assert_eq!(manager.mutual_relations().len(), 0);
        assert_eq!(manager.one_way_relations().len(), 0);
        assert_eq!(manager.royal_marriages().len(), 1);
        assert_eq!(manager.annexations().len(), 0);
        assert_eq!(manager.dependencies().len(), 0);
    }
}

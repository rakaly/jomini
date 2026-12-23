use crate::{
    Eu5Date,
    models::{
        CountryId,
        de::{deserialize_entries, deserialize_pairs},
    },
};
use arena_serde::ArenaDeserialize;

#[derive(Debug, Default, PartialEq, ArenaDeserialize)]
pub struct InternationalOrganizationManager<'bump> {
    /// The organizations that exist at the save's date.
    #[arena(default, deserialize_with = "deserialize_entries")]
    pub database: &'bump [InternationalOrganization<'bump>],
}

impl<'bump> InternationalOrganizationManager<'bump> {
    /// The unions of countries under one ruler. A country is in one union at
    /// most. A union is not a subject relation, so its members do not show up
    /// as dependencies.
    pub fn unions(&self) -> impl Iterator<Item = &'bump InternationalOrganization<'bump>> {
        self.database
            .iter()
            .filter(|x| x.kind == InternationalOrganizationKind::Union)
    }
}

#[derive(Debug, PartialEq, ArenaDeserialize)]
pub struct InternationalOrganization<'bump> {
    #[arena(alias = "type")]
    pub kind: InternationalOrganizationKind,
    pub creation_date: Option<Eu5Date>,
    /// The members and when each one joined.
    #[arena(
        default,
        alias = "joined_dates",
        deserialize_with = "deserialize_pairs"
    )]
    pub members: &'bump [(CountryId, Eu5Date)],
    #[arena(default, alias = "countries_with_special_status_v2")]
    status_holders: SpecialStatuses<'bump>,
    #[arena(alias = "leader")]
    recorded_leader: Option<CountryId>,
}

#[derive(Debug, Default, PartialEq, ArenaDeserialize)]
struct SpecialStatuses<'bump> {
    #[arena(default)]
    senior_partner: &'bump [CountryId],
}

impl InternationalOrganization<'_> {
    /// The leading country. Saves before 1.4 do not record a leader, so a
    /// union has its senior partner in that place. They are the same country
    /// in every union that has both. A union can be without a leader.
    pub fn leader(&self) -> Option<CountryId> {
        self.recorded_leader
            .or(self.status_holders.senior_partner.first().copied())
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, ArenaDeserialize)]
#[arena(rename_all = "snake_case")]
pub enum InternationalOrganizationKind {
    Union,
    /// Such as the Holy Roman Empire.
    #[arena(other)]
    Other,
}

#[cfg(test)]
mod tests {
    use super::*;
    use jomini::{TextDeserializer, Utf8Encoding};

    /// The 1.3 layout, which no fixture has: no `leader`, and dates with an
    /// hour.
    #[test]
    fn union_from_1_3() {
        let data = "database={
            0={ type=hre joined_dates={ 1807=1424.6.17.6 } }
            1=none
            2={
                type=union
                creation_date=1711.9.16
                countries_with_special_status_v2={
                    senior_partner={ 598 }
                    junior_partner={ 67110946 }
                }
                joined_dates={ 598=1711.9.16 67110946=1746.9.5.4 }
            }
            3={ type=union joined_dates={ 7=1500.1.1 } }
        }";
        let arena = arena_serde::Arena::new();
        let mut deserializer = TextDeserializer::from_slice(data.as_bytes(), Utf8Encoding::new());
        let manager =
            InternationalOrganizationManager::deserialize_in_arena(&mut deserializer, &arena)
                .unwrap();
        assert_eq!(manager.database.len(), 3);
        let unions: Vec<_> = manager.unions().collect();
        assert_eq!(unions[0].leader(), Some(CountryId::new(598)));
        assert_eq!(unions[0].creation_date, Eu5Date::from_ymd_opt(1711, 9, 16));
        let (partner, joined) = unions[0].members[1];
        assert_eq!(partner, CountryId::new(67110946));
        assert_eq!(joined, Eu5Date::parse("1746.9.5.4").unwrap());
        assert_eq!(unions[1].leader(), None);
    }
}

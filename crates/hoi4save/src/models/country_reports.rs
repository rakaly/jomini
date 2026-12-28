use crate::{Hoi4Date, PdsDate};
use jomini::{common::Date, JominiDeserialize};
use serde::{de, Deserialize, Deserializer, Serialize};
use std::fmt;

/// What the game records for a country every 14 days
#[derive(Debug, Clone, Serialize)]
pub struct CountryReports {
    /// Up to three years of complete 14-day periods, oldest first. The dates
    /// differ between countries, and end early for a country that is gone.
    pub factories: Vec<FactoryReport>,

    /// The equipment made since the start of the game
    pub equipment_production: EquipmentProduction,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
pub struct FactoryReport {
    /// The end of the period
    pub date: Hoi4Date,

    /// The average number of factories available to the country, which is not
    /// the number in the states that it controls. Those in occupied states
    /// count only in part, those that work for exports do not count, and
    /// trade and subjects add some.
    pub factories: u32,
}

/// Pieces of equipment
#[derive(JominiDeserialize, Debug, Default, Clone, Serialize)]
pub struct EquipmentProduction {
    /// Tanks of all kinds
    #[jomini(default)]
    pub armor: f64,
    /// Single-engine fighters. Those with two engines are `heavy_fighter`.
    #[jomini(default)]
    pub fighter: f64,
    #[jomini(default)]
    pub heavy_fighter: f64,
    #[jomini(default)]
    pub interceptor: f64,
    #[jomini(default)]
    pub artillery: f64,
    /// Infantry equipment
    #[jomini(default)]
    pub infantry: f64,
}

impl<'de> Deserialize<'de> for CountryReports {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        #[derive(JominiDeserialize)]
        struct Reports {
            /// The slot that the game writes now. It holds running sums, and
            /// the slot after it is the oldest one.
            #[jomini(default)]
            index: usize,
            /// The end of the last complete period
            date: Hoi4Date,
            #[jomini(default, deserialize_with = "deserialize_log")]
            log: Vec<u32>,
            #[jomini(default)]
            equipment_production: EquipmentProduction,
        }

        let mut reports = Reports::deserialize(deserializer)?;
        if reports.index < reports.log.len() {
            reports.log.rotate_left(reports.index);
            reports.log.remove(0);
        }

        let last = reports.date;
        let end = Date::from_ymd(last.year(), last.month(), last.day());
        let periods = (0..reports.log.len() as i32).rev();
        let factories = periods
            .zip(reports.log)
            .map(|(age, factories)| {
                let date = end.add_days(-14 * age);
                FactoryReport {
                    date: Hoi4Date::from_ymdh(date.year(), date.month(), date.day(), last.hour()),
                    factories,
                }
            })
            .collect();

        Ok(CountryReports {
            factories,
            equipment_production: reports.equipment_production,
        })
    }
}

/// The log is a flat list of slots. A slot is a count, then that many values,
/// as the game leaves out zeros at the end. The first value is the number of
/// factories.
fn deserialize_log<'de, D>(deserializer: D) -> Result<Vec<u32>, D::Error>
where
    D: Deserializer<'de>,
{
    struct LogVisitor;

    impl<'de> de::Visitor<'de> for LogVisitor {
        type Value = Vec<u32>;

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("a list of report slots")
        }

        fn visit_seq<A>(self, mut seq: A) -> Result<Self::Value, A::Error>
        where
            A: de::SeqAccess<'de>,
        {
            let mut factories = Vec::new();
            while let Some(count) = seq.next_element::<u32>()? {
                let first = match count {
                    0 => 0,
                    _ => seq.next_element()?.unwrap_or_default(),
                };
                for _ in 1..count {
                    seq.next_element::<de::IgnoredAny>()?;
                }
                factories.push(first);
            }
            Ok(factories)
        }
    }

    deserializer.deserialize_seq(LogVisitor)
}

#[cfg(test)]
mod tests {
    use super::*;
    use jomini::{TextDeserializer, Utf8Encoding};

    /// The slots have different lengths, the game writes slot 1 now, and the
    /// periods span the end of February in a leap year.
    #[test]
    fn factories_are_in_order_with_dates() {
        let data = br#"index=1 days=5 date=1940.3.10.1 log={ 1 12 3 99 4 5 0 2 11 1 }"#;
        let reports: CountryReports = TextDeserializer::from_slice(data, Utf8Encoding::new())
            .deserialize()
            .unwrap();
        let actual: Vec<_> = reports
            .factories
            .iter()
            .map(|x| (x.date.game_fmt().to_string(), x.factories))
            .collect();
        let expected = [("1940.2.10.1", 0), ("1940.2.24.1", 11), ("1940.3.10.1", 12)];
        assert_eq!(actual, expected.map(|(date, x)| (date.to_string(), x)));
    }
}

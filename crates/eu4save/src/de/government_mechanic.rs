use crate::models::{GovernmentMechanic, GovernmentPower};
use serde::{de, Deserialize, Deserializer};
use std::fmt;

impl<'de> Deserialize<'de> for GovernmentMechanic {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        struct GovernmentMechanicVisitor;

        impl<'de> de::Visitor<'de> for GovernmentMechanicVisitor {
            type Value = GovernmentMechanic;

            fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
                formatter.write_str("struct GovernmentMechanic")
            }

            fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
            where
                A: de::MapAccess<'de>,
            {
                let mut mechanic_type = None;
                let mut powers = Vec::new();
                while let Some(key) = map.next_key::<String>()? {
                    if key == "mechanic_type" {
                        mechanic_type = Some(map.next_value()?);
                    } else if let PowerValue(Some(power)) = map.next_value()? {
                        powers.push((key, power));
                    }
                }

                let mechanic_type =
                    mechanic_type.ok_or_else(|| de::Error::missing_field("mechanic_type"))?;
                Ok(GovernmentMechanic {
                    mechanic_type,
                    powers,
                })
            }
        }

        deserializer.deserialize_map(GovernmentMechanicVisitor)
    }
}

/// A government power, or `None` for a value that isn't a block
struct PowerValue(Option<GovernmentPower>);

impl<'de> Deserialize<'de> for PowerValue {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        struct PowerValueVisitor;

        impl<'de> de::Visitor<'de> for PowerValueVisitor {
            type Value = PowerValue;

            fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
                formatter.write_str("a government mechanic value")
            }

            fn visit_bool<E>(self, _v: bool) -> Result<Self::Value, E> {
                Ok(PowerValue(None))
            }

            fn visit_i64<E>(self, _v: i64) -> Result<Self::Value, E> {
                Ok(PowerValue(None))
            }

            fn visit_u64<E>(self, _v: u64) -> Result<Self::Value, E> {
                Ok(PowerValue(None))
            }

            fn visit_f64<E>(self, _v: f64) -> Result<Self::Value, E> {
                Ok(PowerValue(None))
            }

            fn visit_str<E>(self, _v: &str) -> Result<Self::Value, E> {
                Ok(PowerValue(None))
            }

            fn visit_map<A>(self, map: A) -> Result<Self::Value, A::Error>
            where
                A: de::MapAccess<'de>,
            {
                let deserializer = de::value::MapAccessDeserializer::new(map);
                GovernmentPower::deserialize(deserializer).map(|x| PowerValue(Some(x)))
            }
        }

        deserializer.deserialize_map(PowerValueVisitor)
    }
}

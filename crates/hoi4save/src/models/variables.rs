use crate::CountryTag;
use serde::{de, Deserialize, Deserializer, Serialize};
use std::fmt;

/// A variable that the scripts of the game or of a mod set for a country
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct Variable {
    /// Each value of an array is a variable of its own, such as
    /// `ger_war_targets_array^3`, and `^num` is how many there are.
    pub name: String,
    pub value: VariableValue,
}

#[derive(Debug, Clone, PartialEq, Serialize)]
pub enum VariableValue {
    /// A state, a country or another target is a number too.
    Number(f64),
    /// Only `random` of newer saves
    List(Vec<f64>),
}

/// The variables of one country, in the order of the save. A mod can have more
/// than a million in all, so [`Country`](super::Country) leaves them out.
///
/// It is read from the save as a whole. `None` when no country has the tag.
pub(crate) struct CountryVariables(pub CountryTag);

impl<'de> de::DeserializeSeed<'de> for CountryVariables {
    type Value = Option<Vec<Variable>>;

    fn deserialize<D: Deserializer<'de>>(self, deserializer: D) -> Result<Self::Value, D::Error> {
        let countries = Field {
            name: "countries",
            seed: Field {
                name: self.0.as_str(),
                seed: Field {
                    name: "variables",
                    seed: Variables,
                },
            },
        };
        let country = deserializer.deserialize_struct("Hoi4Save", &["countries"], countries)?;
        Ok(country.flatten().map(Option::unwrap_or_default))
    }
}

/// The value of one key, or `None` without it
#[derive(Clone, Copy)]
struct Field<'a, S> {
    name: &'a str,
    seed: S,
}

impl<'de, S: de::DeserializeSeed<'de> + Copy> de::DeserializeSeed<'de> for Field<'_, S> {
    type Value = Option<S::Value>;

    fn deserialize<D: Deserializer<'de>>(self, deserializer: D) -> Result<Self::Value, D::Error> {
        deserializer.deserialize_map(self)
    }
}

impl<'de, S: de::DeserializeSeed<'de> + Copy> de::Visitor<'de> for Field<'_, S> {
    type Value = Option<S::Value>;

    fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
        write!(formatter, "a map with {}", self.name)
    }

    fn visit_map<A: de::MapAccess<'de>>(self, mut map: A) -> Result<Self::Value, A::Error> {
        let mut found = None;
        while let Some(is_wanted) = map.next_key_seed(IsKey(self.name))? {
            if is_wanted {
                found = Some(map.next_value_seed(self.seed)?);
            } else {
                map.next_value::<de::IgnoredAny>()?;
            }
        }
        Ok(found)
    }

    /// An empty block
    fn visit_seq<A: de::SeqAccess<'de>>(self, _: A) -> Result<Self::Value, A::Error> {
        Ok(None)
    }
}

struct IsKey<'a>(&'a str);

impl<'de> de::DeserializeSeed<'de> for IsKey<'_> {
    type Value = bool;

    fn deserialize<D: Deserializer<'de>>(self, deserializer: D) -> Result<bool, D::Error> {
        deserializer.deserialize_identifier(self)
    }
}

impl de::Visitor<'_> for IsKey<'_> {
    type Value = bool;

    fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
        formatter.write_str("a key")
    }

    fn visit_str<E>(self, key: &str) -> Result<bool, E> {
        Ok(key == self.0)
    }
}

#[derive(Clone, Copy)]
struct Variables;

impl<'de> de::DeserializeSeed<'de> for Variables {
    type Value = Vec<Variable>;

    fn deserialize<D: Deserializer<'de>>(self, deserializer: D) -> Result<Self::Value, D::Error> {
        deserializer.deserialize_map(self)
    }
}

impl<'de> de::Visitor<'de> for Variables {
    type Value = Vec<Variable>;

    fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
        formatter.write_str("the variables of a country")
    }

    fn visit_map<A: de::MapAccess<'de>>(self, mut map: A) -> Result<Self::Value, A::Error> {
        let mut variables = Vec::new();
        while let Some((name, value)) = map.next_entry()? {
            variables.push(Variable { name, value });
        }
        Ok(variables)
    }
}

impl<'de> Deserialize<'de> for VariableValue {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        struct ValueVisitor;

        impl<'de> de::Visitor<'de> for ValueVisitor {
            type Value = VariableValue;

            fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
                formatter.write_str("a number or a list of numbers")
            }

            fn visit_f64<E>(self, v: f64) -> Result<Self::Value, E> {
                Ok(VariableValue::Number(v))
            }

            fn visit_i32<E>(self, v: i32) -> Result<Self::Value, E> {
                Ok(VariableValue::Number(v.into()))
            }

            fn visit_i64<E>(self, v: i64) -> Result<Self::Value, E> {
                Ok(VariableValue::Number(v as f64))
            }

            fn visit_u32<E>(self, v: u32) -> Result<Self::Value, E> {
                Ok(VariableValue::Number(v.into()))
            }

            fn visit_u64<E>(self, v: u64) -> Result<Self::Value, E> {
                Ok(VariableValue::Number(v as f64))
            }

            fn visit_str<E: de::Error>(self, v: &str) -> Result<Self::Value, E> {
                let number = v.parse().map_err(|_| E::custom("not a number"))?;
                Ok(VariableValue::Number(number))
            }

            fn visit_seq<A: de::SeqAccess<'de>>(self, seq: A) -> Result<Self::Value, A::Error> {
                let seq = de::value::SeqAccessDeserializer::new(seq);
                Ok(VariableValue::List(Vec::deserialize(seq)?))
            }
        }

        deserializer.deserialize_any(ValueVisitor)
    }
}

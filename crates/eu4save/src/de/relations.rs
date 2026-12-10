use crate::{models::Relation, CountryTag};
use serde::{de, Deserialize, Deserializer};
use std::fmt;

/// Leaves out the relations that equal the default, as almost all of them have
/// none of the fields of [`Relation`].
///
/// Relations are up to a quarter of a late game save, so a tag is only parsed
/// when its relation is kept. Inlined into the visitor of a country, the loop
/// would compete for registers with its fields.
#[inline(never)]
pub(crate) fn deserialize_relations<'de, D>(
    deserializer: D,
) -> Result<Vec<(CountryTag, Relation)>, D::Error>
where
    D: Deserializer<'de>,
{
    struct RelationsVisitor;

    impl<'de> de::Visitor<'de> for RelationsVisitor {
        type Value = Vec<(CountryTag, Relation)>;

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("a map of relations by country")
        }

        fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
        where
            A: de::MapAccess<'de>,
        {
            let mut relations = Vec::new();
            while let Some(RawTag(tag)) = map.next_key()? {
                let relation = map.next_value::<Relation>()?;
                if relation != Relation::default() {
                    let tag = CountryTag::create(tag).map_err(de::Error::custom)?;
                    relations.push((tag, relation));
                }
            }

            Ok(relations)
        }
    }

    deserializer.deserialize_map(RelationsVisitor)
}

/// The bytes of a tag, not yet validated. A tag that is not three bytes is all
/// zeros, which is not valid either.
struct RawTag([u8; 3]);

impl<'de> Deserialize<'de> for RawTag {
    #[inline]
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        struct RawTagVisitor;

        impl de::Visitor<'_> for RawTagVisitor {
            type Value = RawTag;

            fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
                formatter.write_str("a country tag")
            }

            #[inline]
            fn visit_bytes<E>(self, v: &[u8]) -> Result<Self::Value, E>
            where
                E: de::Error,
            {
                Ok(RawTag(v.try_into().unwrap_or_default()))
            }

            #[inline]
            fn visit_str<E>(self, v: &str) -> Result<Self::Value, E>
            where
                E: de::Error,
            {
                self.visit_bytes(v.as_bytes())
            }
        }

        deserializer.deserialize_bytes(RawTagVisitor)
    }
}

#[cfg(test)]
mod tests {
    use crate::{file::Eu4Modeller, models::Relation, CountryTag, Encoding, Eu4Error};
    use jomini::JominiDeserialize;

    #[derive(JominiDeserialize)]
    struct Country {
        #[jomini(default, deserialize_with = "super::deserialize_relations")]
        active_relations: Vec<(CountryTag, Relation)>,
        after: i32,
    }

    struct Tokens;

    impl jomini::binary::TokenResolver for Tokens {
        fn resolve(&self, token: u16) -> Option<&str> {
            match token {
                0x9000 => Some("active_relations"),
                0x9001 => Some("truce"),
                0x9002 => Some("after"),
                _ => None,
            }
        }

        fn is_empty(&self) -> bool {
            false
        }
    }

    /// The relations that are kept, as their tag and whether it is a truce
    fn parse(data: &[u8], encoding: Encoding) -> Result<Vec<(String, bool)>, Eu4Error> {
        let mut modeller = Eu4Modeller::from_reader(data, Tokens).with_encoding(encoding);
        let country: Country = modeller.deserialize()?;
        assert_eq!(country.after, 1);
        let relations = country.active_relations.iter();
        Ok(relations.map(|(t, r)| (t.to_string(), r.truce)).collect())
    }

    fn parse_text(relations: &str) -> Result<Vec<(String, bool)>, Eu4Error> {
        let data = format!("active_relations={{ {relations} }} after=1");
        parse(data.as_bytes(), Encoding::Text)
    }

    #[test]
    fn default_relations_are_left_out() {
        let actual = parse_text("SWE={ trust=50 truce=yes } FRA={ trust=50 } ENG={ truce=yes }");
        assert_eq!(
            actual.unwrap(),
            [(String::from("SWE"), true), (String::from("ENG"), true)]
        );

        for input in ["", "ENG={ }", "ENG={ truce=no }"] {
            assert_eq!(parse_text(input).unwrap(), [], "{input}");
        }
        assert_eq!(parse(b"after=1", Encoding::Text).unwrap(), []);
    }

    #[test]
    fn malformed_relations() {
        for input in ["ENG=1", "ENG={ truce={ } }", "ENG={ truce=yes truce=yes }"] {
            assert!(parse_text(input).is_err(), "{input}");
        }
    }

    #[test]
    fn tags_of_relations_that_are_left_out_are_not_validated() {
        for tag in ["ENGL", "E_G"] {
            assert!(parse_text(&format!("{tag}={{ truce=yes }}")).is_err());
            assert_eq!(parse_text(&format!("{tag}={{ }}")).unwrap(), []);
        }
    }

    #[test]
    fn binary_relations() {
        // active_relations={ ENG={ truce=yes } FRA={ 0x9003=1 } } after=1
        let mut data = vec![0x00, 0x90, 1, 0, 3, 0];
        data.extend([0x0f, 0, 3, 0, b'E', b'N', b'G', 1, 0, 3, 0]);
        data.extend([0x01, 0x90, 1, 0, 0x0e, 0, 1, 4, 0]);
        data.extend([0x0f, 0, 3, 0, b'F', b'R', b'A', 1, 0, 3, 0]);
        data.extend([0x03, 0x90, 1, 0, 0x0c, 0, 1, 0, 0, 0, 4, 0]);
        data.extend([4, 0, 0x02, 0x90, 1, 0, 0x0c, 0, 1, 0, 0, 0]);

        let actual = parse(&data, Encoding::Binary).unwrap();
        assert_eq!(actual, [(String::from("ENG"), true)]);
    }
}

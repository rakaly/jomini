use arena_serde::{Arena, ArenaDeserialize, ArenaSeed};
use serde::de::{DeserializeSeed, Deserializer, Error as _, Visitor, value::Error};

fn parse<'bump, T: ArenaDeserialize<'bump>>(arena: &'bump Arena, json: &str) -> T {
    let mut de = serde_json::Deserializer::from_str(json);
    ArenaSeed::<T>::new(arena).deserialize(&mut de).unwrap()
}

fn parse_err<'bump, T: ArenaDeserialize<'bump>>(arena: &'bump Arena, json: &str) -> String {
    let mut de = serde_json::Deserializer::from_str(json);
    match ArenaSeed::<T>::new(arena).deserialize(&mut de) {
        Ok(_) => panic!("expected an error"),
        Err(e) => e.to_string(),
    }
}

fn shout<'de, 'arena, D: Deserializer<'de>>(
    deserializer: D,
    arena: &'arena Arena,
) -> Result<&'arena str, D::Error> {
    let text = <&str>::deserialize_in_arena(deserializer, arena)?;
    Ok(arena.alloc_str(&text.to_uppercase()))
}

#[derive(Debug, PartialEq, ArenaDeserialize)]
struct OtherLifetime<'a> {
    #[arena(deserialize_with = "shout")]
    name: &'a str,
    #[arena(duplicated)]
    tags: &'a [&'a str],
}

#[test]
fn deserialize_with_accepts_any_lifetime_name() {
    let arena = Arena::new();
    assert_eq!(
        parse::<OtherLifetime>(&arena, r#"{"name": "bob", "tags": "x", "tags": "y"}"#),
        OtherLifetime {
            name: "BOB",
            tags: &["x", "y"],
        }
    );
}

/// The lifetime that serde code conventionally gives to the input.
#[derive(Debug, PartialEq, ArenaDeserialize)]
struct DeLifetime<'de> {
    #[arena(deserialize_with = "shout")]
    name: &'de str,
}

#[test]
fn arena_lifetime_may_be_named_de() {
    let arena = Arena::new();
    assert_eq!(
        parse::<DeLifetime>(&arena, r#"{"name": "bob"}"#),
        DeLifetime { name: "BOB" }
    );
}

#[derive(Debug, PartialEq, ArenaDeserialize)]
struct Generic<'bump, T: ArenaDeserialize<'bump>, V = u8, const N: usize = 2>
where
    V: ArenaDeserialize<'bump>,
    [u8; N]: for<'x> serde::Deserialize<'x>,
{
    #[arena(deserialize_with = "shout")]
    name: &'bump str,
    #[arena(deserialize_with = "T::deserialize_in_arena")]
    custom: T,
    items: &'bump [T],
    value: V,
    array: [u8; N],
}

#[test]
fn type_and_const_parameters() {
    let arena = Arena::new();
    assert_eq!(
        parse::<Generic<&str>>(
            &arena,
            r#"{"name": "n", "custom": "c", "items": ["a", "b"], "value": 1, "array": [1, 2]}"#
        ),
        Generic {
            name: "N",
            custom: "c",
            items: &["a", "b"],
            value: 1,
            array: [1, 2],
        }
    );
}

#[derive(Debug, PartialEq, ArenaDeserialize)]
struct GenericWithoutLifetime<D>
where
    D: for<'x> ArenaDeserialize<'x>,
{
    value: D,
}

#[test]
fn type_parameter_without_a_lifetime() {
    let arena = Arena::new();
    assert_eq!(
        parse::<GenericWithoutLifetime<u32>>(&arena, r#"{"value": 1}"#),
        GenericWithoutLifetime { value: 1 }
    );
}

#[derive(Debug, PartialEq, ArenaDeserialize)]
struct Raw {
    r#type: u32,
}

#[derive(Debug, PartialEq, ArenaDeserialize)]
#[allow(non_camel_case_types)]
enum RawVariant {
    r#type,
}

#[test]
fn raw_identifiers_drop_the_prefix() {
    let arena = Arena::new();
    assert_eq!(parse::<Raw>(&arena, r#"{"type": 1}"#), Raw { r#type: 1 });
    assert_eq!(parse::<RawVariant>(&arena, r#""type""#), RawVariant::r#type);

    let missing = parse_err::<Raw>(&arena, "{}");
    assert!(missing.contains("missing field `type`"), "{missing}");
    let duplicate = parse_err::<Raw>(&arena, r#"{"type": 1, "type": 2}"#);
    assert!(duplicate.contains("duplicate field `type`"), "{duplicate}");
}

#[derive(Debug, PartialEq, ArenaDeserialize)]
struct Renamed<'bump> {
    #[arena(rename = "tax-base", alias = "tax", alias = "base")]
    tax_base: u32,
    #[arena(rename = "tag", duplicated)]
    tags: &'bump [&'bump str],
    #[arena(rename = "Name", default, deserialize_with = "shout")]
    name: &'bump str,
}

#[test]
fn rename_replaces_the_field_name() {
    let arena = Arena::new();
    assert_eq!(
        parse::<Renamed>(
            &arena,
            r#"{"tax-base": 1, "tag": "a", "tag": "b", "Name": "n"}"#
        ),
        Renamed {
            tax_base: 1,
            tags: &["a", "b"],
            name: "N",
        }
    );

    // The name of the Rust field is an unknown key.
    let missing = parse_err::<Renamed>(&arena, r#"{"tax_base": 1}"#);
    assert!(missing.contains("missing field `tax-base`"), "{missing}");
}

#[test]
fn rename_keeps_aliases() {
    let arena = Arena::new();
    for json in [r#"{"tax": 1}"#, r#"{"base": 1}"#] {
        assert_eq!(parse::<Renamed>(&arena, json).tax_base, 1);
    }

    let duplicate = parse_err::<Renamed>(&arena, r#"{"tax-base": 1, "tax": 2}"#);
    assert!(
        duplicate.contains("duplicate field `tax-base`"),
        "{duplicate}"
    );
}

#[derive(Debug, PartialEq, ArenaDeserialize)]
struct Empty {}

#[test]
fn empty_struct_ignores_fields() {
    let arena = Arena::new();
    assert_eq!(parse::<Empty>(&arena, "{}"), Empty {});
    assert_eq!(parse::<Empty>(&arena, r#"{"a": [1]}"#), Empty {});
}

/// Fails with the struct name and fields that it is asked for.
struct ReportStruct;

impl<'de> Deserializer<'de> for ReportStruct {
    type Error = Error;

    fn deserialize_any<V: Visitor<'de>>(self, _visitor: V) -> Result<V::Value, Error> {
        unreachable!()
    }

    fn deserialize_struct<V: Visitor<'de>>(
        self,
        name: &'static str,
        fields: &'static [&'static str],
        _visitor: V,
    ) -> Result<V::Value, Error> {
        Err(Error::custom(format!("{name}: {}", fields.join(","))))
    }

    serde::forward_to_deserialize_any! {
        bool i8 i16 i32 i64 i128 u8 u16 u32 u64 u128 f32 f64 char str string
        bytes byte_buf option unit unit_struct newtype_struct seq tuple
        tuple_struct map enum identifier ignored_any
    }
}

#[test]
fn deserializer_receives_plain_field_names() {
    let arena = Arena::new();
    let err = OtherLifetime::deserialize_in_arena(ReportStruct, &arena).unwrap_err();
    assert_eq!(err.to_string(), "OtherLifetime: name,tags");
    let err = Raw::deserialize_in_arena(ReportStruct, &arena).unwrap_err();
    assert_eq!(err.to_string(), "Raw: type");
    let err = Renamed::deserialize_in_arena(ReportStruct, &arena).unwrap_err();
    assert_eq!(err.to_string(), "Renamed: tax-base,tag,Name");
}

/// Names in scope at the derive do not change what the generated code means.
mod shadowed {
    use arena_serde::ArenaDeserialize;

    #[allow(dead_code)]
    type Result<T> = std::result::Result<T, ()>;
    #[allow(dead_code)]
    struct String;
    #[allow(dead_code)]
    mod serde {}

    #[derive(Debug, PartialEq, ArenaDeserialize)]
    pub struct Struct<'bump> {
        pub name: &'bump str,
    }

    #[derive(Debug, PartialEq, ArenaDeserialize)]
    pub struct Newtype(pub u8);

    #[derive(Debug, PartialEq, ArenaDeserialize)]
    pub enum Enum {
        A,
    }
}

#[test]
fn generated_code_ignores_shadowed_names() {
    let arena = Arena::new();
    assert_eq!(
        parse::<shadowed::Struct>(&arena, r#"{"name": "a"}"#),
        shadowed::Struct { name: "a" }
    );
    assert_eq!(
        parse::<shadowed::Newtype>(&arena, "1"),
        shadowed::Newtype(1)
    );
    assert_eq!(parse::<shadowed::Enum>(&arena, r#""A""#), shadowed::Enum::A);
}

use super::{
    format::{BinaryFormat, FlavorFormat},
    lexer::{LexemeId, Lexer},
};
use crate::{
    BinarySourceExt, DeserializeError, DeserializeErrorKind, Error, ErrorKind, ParserSource,
    binary::{BinaryFlavor, FailedResolveStrategy, TokenResolver},
    de::ColorSequence,
};
use serde::de::{
    self, Deserialize, DeserializeOwned, DeserializeSeed, MapAccess, SeqAccess, Visitor,
};
use std::{borrow::Cow, io::Read};

/// Serde deserializer over a streaming binary reader.
///
/// Wraps a [`BinaryFormatDeserializer`] using the crate's built-in
/// `FlavorFormat`, which bridges a [`BinaryFlavor`] and a [`TokenResolver`].
pub struct BinaryReaderDeserializer<'r, 'res, RES, F> {
    de: BinaryFormatDeserializer<'r, FlavorFormat<F, &'res RES>>,
}

impl<'r, 'res: 'r, RES: TokenResolver, F: BinaryFlavor> BinaryReaderDeserializer<'r, 'res, RES, F> {
    /// Deserialize into the provided type.
    pub fn deserialize<T>(&mut self) -> Result<T, Error>
    where
        T: DeserializeOwned,
    {
        self.de.deserialize()
    }
}

impl<'de, 'res: 'de, RES: TokenResolver, F: BinaryFlavor> de::Deserializer<'de>
    for &mut BinaryReaderDeserializer<'de, 'res, RES, F>
{
    type Error = Error;

    fn deserialize_any<V>(self, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        de::Deserializer::deserialize_any(&mut self.de, visitor)
    }

    fn deserialize_map<V>(self, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        de::Deserializer::deserialize_map(&mut self.de, visitor)
    }

    fn deserialize_struct<V>(
        self,
        name: &'static str,
        fields: &'static [&'static str],
        visitor: V,
    ) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        de::Deserializer::deserialize_struct(&mut self.de, name, fields, visitor)
    }

    serde::forward_to_deserialize_any! {
        bool i8 i16 i32 i64 i128 u8 u16 u32 u64 u128 f32 f64 char str string
        bytes byte_buf option unit unit_struct newtype_struct seq tuple
        tuple_struct enum ignored_any identifier
    }
}

/// On-demand binary deserializer
pub struct OndemandBinaryDeserializer<'data, 'res: 'data, RES, F> {
    parser: Lexer<'data>,
    config: BinaryConfig<'res, RES, F>,
}

impl<'de, RES: TokenResolver, E: BinaryFlavor> OndemandBinaryDeserializer<'de, '_, RES, E> {
    /// Deserialize into provided type
    pub fn deserialize<T>(&mut self) -> Result<T, Error>
    where
        T: Deserialize<'de>,
    {
        T::deserialize(self)
    }
}

impl<'de, RES: TokenResolver, F: BinaryFlavor> de::Deserializer<'de>
    for &'_ mut OndemandBinaryDeserializer<'de, '_, RES, F>
{
    type Error = Error;

    fn deserialize_any<V>(self, _visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        Err(Error::from(DeserializeError {
            kind: DeserializeErrorKind::Unsupported(
                "root deserializer can only work with key value pairs",
            ),
        }))
    }

    fn deserialize_map<V>(self, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        visitor.visit_map(OndemandMap::new(self, true))
    }

    fn deserialize_struct<V>(
        self,
        _name: &'static str,
        _fields: &'static [&'static str],
        visitor: V,
    ) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        self.deserialize_map(visitor)
    }

    serde::forward_to_deserialize_any! {
        bool i8 i16 i32 i64 i128 u8 u16 u32 u64 u128 f32 f64 char str string
        bytes byte_buf option unit unit_struct newtype_struct seq tuple
        tuple_struct enum ignored_any identifier
    }
}

struct OndemandMap<'a, 'de: 'a, 'res: 'de, RES: 'a, F> {
    de: &'a mut OndemandBinaryDeserializer<'de, 'res, RES, F>,
    root: bool,
}

impl<'a, 'de: 'a, 'res: 'de, RES: 'a, F> OndemandMap<'a, 'de, 'res, RES, F> {
    fn new(de: &'a mut OndemandBinaryDeserializer<'de, 'res, RES, F>, root: bool) -> Self {
        OndemandMap { de, root }
    }
}

impl<'de, 'res: 'de, RES: TokenResolver, F: BinaryFlavor> MapAccess<'de>
    for OndemandMap<'_, 'de, 'res, RES, F>
{
    type Error = Error;

    fn next_key_seed<K>(&mut self, seed: K) -> Result<Option<K::Value>, Self::Error>
    where
        K: DeserializeSeed<'de>,
    {
        loop {
            match self.de.parser.read_id() {
                Ok(LexemeId::CLOSE) if self.root => {
                    return Err(root_close(self.de.parser.position() - 2));
                }
                Ok(LexemeId::CLOSE) => return Ok(None),
                // Ghost object
                Ok(LexemeId::OPEN) => self.de.parser.skip_value(LexemeId::OPEN)?,
                Ok(token) => {
                    return seed
                        .deserialize(OndemandTokenDeserializer {
                            de: &mut *self.de,
                            token,
                        })
                        .map(Some);
                }
                // Only the end of the data ends the root. A lone last byte
                // doesn't.
                Err(_) if self.root && self.de.parser.remainder().is_empty() => return Ok(None),
                Err(e) => return Err(e.into()),
            }
        }
    }

    fn next_value_seed<V>(&mut self, seed: V) -> Result<V::Value, Self::Error>
    where
        V: DeserializeSeed<'de>,
    {
        let mut token = self.de.parser.read_id()?;
        if token == LexemeId::EQUAL {
            token = self.de.parser.read_id()?;
        }

        seed.deserialize(OndemandTokenDeserializer {
            de: &mut *self.de,
            token,
        })
    }
}

struct OndemandTokenDeserializer<'a, 'de: 'a, 'res: 'de, RES: 'a, F> {
    de: &'a mut OndemandBinaryDeserializer<'de, 'res, RES, F>,
    token: LexemeId,
}

impl<'a, 'de: 'a, 'res: 'de, RES: TokenResolver, F: BinaryFlavor>
    OndemandTokenDeserializer<'a, 'de, 'res, RES, F>
{
    /// Visit the container whose open was read. See
    /// [`BinaryFormatDeserializer::visit_container_seq`].
    fn visit_container_seq<V>(self, visitor: V) -> Result<V::Value, Error>
    where
        V: de::Visitor<'de>,
    {
        let start = self.de.parser.position();
        let mut seq = OndemandSeq::new(self.de);
        let result = match visitor.visit_seq(&mut seq) {
            Ok(result) => result,
            Err(err) => {
                let parser = &mut seq.de.parser;
                if parser.position() == start {
                    // The error of the visitor says more than that the data
                    // ends in the container.
                    let _ = parser.skip_value(LexemeId::OPEN);
                }
                return Err(err);
            }
        };

        if !seq.hit_end {
            // For when we are deserializing an array that doesn't read
            // the closing token
            let ender = self.de.parser.read_id()?;
            if ender != LexemeId::CLOSE {
                return Err(Error::invalid_syntax(
                    "Expected sequence to be terminated with an end token",
                    self.de.parser.position(),
                ));
            }
        }
        Ok(result)
    }

    fn deser<V>(self, visitor: V) -> Result<V::Value, Error>
    where
        V: de::Visitor<'de>,
    {
        match self.token {
            LexemeId::QUOTED | LexemeId::UNQUOTED | LexemeId::STR_SAV03 => {
                let data = self.de.parser.read_string()?;
                match self.de.config.flavor.decode(data.as_bytes()) {
                    Cow::Borrowed(x) => visitor.visit_borrowed_str(x),
                    Cow::Owned(x) => visitor.visit_string(x),
                }
            }
            // Zero-payload empty string: no length prefix to read.
            LexemeId::EMPTY_STRING => visitor.visit_borrowed_str(""),
            LexemeId::U32 => visitor.visit_u32(self.de.parser.read_u32()?),
            LexemeId::I32 => visitor.visit_i32(self.de.parser.read_i32()?),
            LexemeId::U64 => visitor.visit_u64(self.de.parser.read_u64()?),
            LexemeId::I64 => visitor.visit_i64(self.de.parser.read_i64()?),
            LexemeId::BOOL => visitor.visit_bool(self.de.parser.read_bool()?),
            LexemeId::F32 => {
                visitor.visit_f32(self.de.config.flavor.visit_f32(self.de.parser.read_f32()?))
            }
            LexemeId::F64 => {
                visitor.visit_f64(self.de.config.flavor.visit_f64(self.de.parser.read_f64()?))
            }
            lexeme if lexeme.is_fixed5() => visitor.visit_f64(
                self.de
                    .config
                    .flavor
                    .visit_f64(self.de.parser.read_compact_f64(lexeme)?),
            ),
            LexemeId::OPEN => self.visit_container_seq(visitor),
            LexemeId::RGB => {
                let rgb = self.de.parser.read_rgb()?;
                visitor.visit_seq(ColorSequence::new(rgb))
            }
            LexemeId::CLOSE | LexemeId::EQUAL => Err(Error::invalid_syntax(
                "unexpected token encountered",
                self.de.parser.position(),
            )),
            LexemeId::LOOKUP_U8
            | LexemeId::LOOKUP_U8_ALT
            | LexemeId::LOOKUP_U16
            | LexemeId::LOOKUP_U16_ALT
            | LexemeId::LOOKUP_U24
            | LexemeId::LOOKUP_U24_ALT
            | LexemeId::LOOKUP_U32
            | LexemeId::LOOKUP_U32_ALT
            | LexemeId::LOOKUP_U8_SAV03
            | LexemeId::LOOKUP_U16_SAV03
            | LexemeId::LOOKUP_U24_SAV03
            | LexemeId::LOOKUP_U32_SAV03 => {
                let index = match self.token {
                    LexemeId::LOOKUP_U8 | LexemeId::LOOKUP_U8_ALT | LexemeId::LOOKUP_U8_SAV03 => {
                        self.de.parser.read_lookup_u8()? as u32
                    }
                    LexemeId::LOOKUP_U16
                    | LexemeId::LOOKUP_U16_ALT
                    | LexemeId::LOOKUP_U16_SAV03 => self.de.parser.read_lookup_u16()? as u32,
                    LexemeId::LOOKUP_U24
                    | LexemeId::LOOKUP_U24_ALT
                    | LexemeId::LOOKUP_U24_SAV03 => self.de.parser.read_lookup_u24()?,
                    LexemeId::LOOKUP_U32
                    | LexemeId::LOOKUP_U32_ALT
                    | LexemeId::LOOKUP_U32_SAV03 => self.de.parser.read_lookup_u32()?,
                    _ => unreachable!(),
                };

                match self.de.config.resolver.lookup(index) {
                    Some(value) => visitor.visit_borrowed_str(value),
                    None => match self.de.config.failed_resolve_strategy {
                        FailedResolveStrategy::Error => Err(Error::from(DeserializeError {
                            kind: DeserializeErrorKind::UnknownToken { token_id: index },
                        })),
                        FailedResolveStrategy::Stringify => {
                            visitor.visit_string(format!("{}", index))
                        }
                        FailedResolveStrategy::Ignore => {
                            visitor.visit_borrowed_str("__internal_identifier_ignore")
                        }
                    },
                }
            }
            LexemeId(s) => match self.de.config.resolver.resolve(s) {
                Some(id) => visitor.visit_borrowed_str(id),
                None => match self.de.config.failed_resolve_strategy {
                    FailedResolveStrategy::Error => Err(Error::from(DeserializeError {
                        kind: DeserializeErrorKind::UnknownToken { token_id: s as u32 },
                    })),
                    FailedResolveStrategy::Stringify => visitor.visit_string(format!("0x{:x}", s)),
                    FailedResolveStrategy::Ignore => {
                        visitor.visit_borrowed_str("__internal_identifier_ignore")
                    }
                },
            },
        }
    }
}

macro_rules! deserialize_scalar {
    ($method:ident) => {
        fn $method<V>(self, visitor: V) -> Result<V::Value, Self::Error>
        where
            V: de::Visitor<'de>,
        {
            self.deser(visitor)
        }
    };
}

impl<'a, 'de: 'a, 'res: 'de, RES: TokenResolver, F: BinaryFlavor> de::Deserializer<'de>
    for OndemandTokenDeserializer<'a, 'de, 'res, RES, F>
{
    type Error = Error;

    deserialize_scalar!(deserialize_any);
    deserialize_scalar!(deserialize_i8);
    deserialize_scalar!(deserialize_i16);
    deserialize_scalar!(deserialize_u8);
    deserialize_scalar!(deserialize_char);
    deserialize_scalar!(deserialize_identifier);

    fn deserialize_bytes<V>(self, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: de::Visitor<'de>,
    {
        match self.token {
            LexemeId::QUOTED | LexemeId::UNQUOTED | LexemeId::STR_SAV03 => {
                let data = self.de.parser.read_string()?;
                visitor.visit_borrowed_bytes(data.as_bytes())
            }
            _ => self.deser(visitor),
        }
    }

    fn deserialize_byte_buf<V>(self, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: de::Visitor<'de>,
    {
        self.deserialize_bytes(visitor)
    }

    fn deserialize_bool<V>(self, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        if self.token == LexemeId::BOOL {
            visitor.visit_bool(self.de.parser.read_bool()?)
        } else {
            self.deser(visitor)
        }
    }

    fn deserialize_u16<V>(self, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        if self.token.is_id() {
            let LexemeId(x) = self.token;
            visitor.visit_u16(x)
        } else {
            self.deser(visitor)
        }
    }

    fn deserialize_i32<V>(self, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        if self.token == LexemeId::I32 {
            visitor.visit_i32(self.de.parser.read_i32()?)
        } else {
            self.deser(visitor)
        }
    }

    fn deserialize_u32<V>(self, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        match self.token {
            LexemeId::U32 => visitor.visit_u32(self.de.parser.read_u32()?),
            LexemeId::LOOKUP_U8 | LexemeId::LOOKUP_U8_ALT | LexemeId::LOOKUP_U8_SAV03 => {
                visitor.visit_u32(self.de.parser.read_lookup_u8()? as u32)
            }
            LexemeId::LOOKUP_U16 | LexemeId::LOOKUP_U16_ALT | LexemeId::LOOKUP_U16_SAV03 => {
                visitor.visit_u32(self.de.parser.read_lookup_u16()? as u32)
            }
            LexemeId::LOOKUP_U24 | LexemeId::LOOKUP_U24_ALT | LexemeId::LOOKUP_U24_SAV03 => {
                visitor.visit_u32(self.de.parser.read_lookup_u24()?)
            }
            LexemeId::LOOKUP_U32 | LexemeId::LOOKUP_U32_ALT | LexemeId::LOOKUP_U32_SAV03 => {
                visitor.visit_u32(self.de.parser.read_lookup_u32()?)
            }
            _ => self.deser(visitor),
        }
    }

    fn deserialize_u64<V>(self, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        if self.token == LexemeId::U64 {
            visitor.visit_u64(self.de.parser.read_u64()?)
        } else {
            self.deser(visitor)
        }
    }

    fn deserialize_i64<V>(self, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        if self.token == LexemeId::I64 {
            visitor.visit_i64(self.de.parser.read_i64()?)
        } else {
            self.deser(visitor)
        }
    }

    fn deserialize_f32<V>(self, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        if self.token == LexemeId::F32 {
            visitor.visit_f32(self.de.config.flavor.visit_f32(self.de.parser.read_f32()?))
        } else {
            self.deser(visitor)
        }
    }

    fn deserialize_f64<V>(self, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        if self.token == LexemeId::F64 {
            visitor.visit_f64(self.de.config.flavor.visit_f64(self.de.parser.read_f64()?))
        } else {
            self.deser(visitor)
        }
    }

    fn deserialize_str<V>(self, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        self.deserialize_string(visitor)
    }

    fn deserialize_string<V>(self, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        if self.token == LexemeId::QUOTED
            || self.token == LexemeId::UNQUOTED
            || self.token == LexemeId::STR_SAV03
        {
            let data = self.de.parser.read_string()?;
            match self.de.config.flavor.decode(data.as_bytes()) {
                Cow::Borrowed(x) => visitor.visit_borrowed_str(x),
                Cow::Owned(x) => visitor.visit_string(x),
            }
        } else {
            self.deser(visitor)
        }
    }

    fn deserialize_option<V>(self, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        visitor.visit_some(self)
    }

    fn deserialize_unit<V>(self, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        self.deserialize_ignored_any(visitor)
    }

    fn deserialize_unit_struct<V>(
        self,
        _name: &'static str,
        visitor: V,
    ) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        self.deserialize_ignored_any(visitor)
    }

    fn deserialize_newtype_struct<V>(
        self,
        _name: &'static str,
        visitor: V,
    ) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        visitor.visit_newtype_struct(self)
    }

    fn deserialize_seq<V>(self, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        if self.token == LexemeId::OPEN {
            self.visit_container_seq(visitor)
        } else if self.token == LexemeId::RGB {
            let rgb = self.de.parser.read_rgb()?;
            visitor.visit_seq(ColorSequence::new(rgb))
        } else {
            self.deser(visitor)
        }
    }

    fn deserialize_tuple<V>(self, _len: usize, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        self.deserialize_seq(visitor)
    }

    fn deserialize_tuple_struct<V>(
        self,
        _name: &'static str,
        _len: usize,
        visitor: V,
    ) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        self.deserialize_seq(visitor)
    }

    fn deserialize_map<V>(self, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        if self.token == LexemeId::OPEN {
            visitor.visit_map(OndemandMap::new(self.de, false))
        } else {
            self.deser(visitor)
        }
    }

    fn deserialize_struct<V>(
        self,
        _name: &'static str,
        _fields: &'static [&'static str],
        visitor: V,
    ) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        self.deserialize_map(visitor)
    }

    fn deserialize_enum<V>(
        self,
        _name: &'static str,
        _variants: &'static [&'static str],
        visitor: V,
    ) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        visitor.visit_enum(OndemandEnum::new(self.de, self.token))
    }

    fn deserialize_ignored_any<V>(self, visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        self.de.parser.skip_value(self.token)?;
        visitor.visit_unit()
    }
}

struct OndemandSeq<'a, 'de: 'a, 'res: 'de, RES: 'a, F> {
    de: &'a mut OndemandBinaryDeserializer<'de, 'res, RES, F>,
    hit_end: bool,
}

impl<'a, 'de: 'a, 'res: 'de, RES: 'a, F> OndemandSeq<'a, 'de, 'res, RES, F> {
    fn new(de: &'a mut OndemandBinaryDeserializer<'de, 'res, RES, F>) -> Self {
        OndemandSeq { de, hit_end: false }
    }
}

impl<'de, 'res: 'de, RES: TokenResolver, F: BinaryFlavor> SeqAccess<'de>
    for OndemandSeq<'_, 'de, 'res, RES, F>
{
    type Error = Error;

    fn next_element_seed<T>(&mut self, seed: T) -> Result<Option<T::Value>, Self::Error>
    where
        T: DeserializeSeed<'de>,
    {
        let mut token = self.de.parser.read_id()?;
        if matches!(token, LexemeId::CLOSE) {
            self.hit_end = true;
            return Ok(None);
        } else if matches!(token, LexemeId::EQUAL) {
            token = self.de.parser.read_id()?;
        }

        seed.deserialize(OndemandTokenDeserializer {
            de: &mut *self.de,
            token,
        })
        .map(Some)
    }
}

struct OndemandEnum<'a, 'de: 'a, 'res: 'de, RES: 'a, F> {
    de: &'a mut OndemandBinaryDeserializer<'de, 'res, RES, F>,
    token: LexemeId,
}

impl<'a, 'de: 'a, 'res: 'de, RES: 'a, F> OndemandEnum<'a, 'de, 'res, RES, F> {
    fn new(de: &'a mut OndemandBinaryDeserializer<'de, 'res, RES, F>, token: LexemeId) -> Self {
        OndemandEnum { de, token }
    }
}

impl<'de, 'res: 'de, RES: TokenResolver, F: BinaryFlavor> de::EnumAccess<'de>
    for OndemandEnum<'_, 'de, 'res, RES, F>
{
    type Error = Error;
    type Variant = Self;

    fn variant_seed<V>(self, seed: V) -> Result<(V::Value, Self), Self::Error>
    where
        V: de::DeserializeSeed<'de>,
    {
        let variant = seed.deserialize(OndemandTokenDeserializer {
            de: self.de,
            token: self.token,
        })?;
        Ok((variant, self))
    }
}

impl<'de, 'res: 'de, RES: TokenResolver, F: BinaryFlavor> de::VariantAccess<'de>
    for OndemandEnum<'_, 'de, 'res, RES, F>
{
    type Error = Error;

    fn unit_variant(self) -> Result<(), Self::Error> {
        Ok(())
    }

    fn newtype_variant_seed<T>(self, _seed: T) -> Result<T::Value, Self::Error>
    where
        T: DeserializeSeed<'de>,
    {
        Err(Error::from(DeserializeError {
            kind: DeserializeErrorKind::Unsupported(
                "unsupported enum deserialization. Please file issue",
            ),
        }))
    }

    fn tuple_variant<V>(self, _len: usize, _visitor: V) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        Err(Error::from(DeserializeError {
            kind: DeserializeErrorKind::Unsupported(
                "unsupported enum deserialization. Please file issue",
            ),
        }))
    }

    fn struct_variant<V>(
        self,
        _fields: &'static [&'static str],
        _visitor: V,
    ) -> Result<V::Value, Self::Error>
    where
        V: Visitor<'de>,
    {
        Err(Error::from(DeserializeError {
            kind: DeserializeErrorKind::Unsupported(
                "unsupported enum deserialization. Please file issue",
            ),
        }))
    }
}

/// A structure to deserialize binary data into Rust values.
///
/// By default, if a token is unable to be resolved then it will be ignored by
/// the default. Construct a custom instance through the `builder` method to
/// tweak this behavior.
///
/// The example below demonstrates how to deserialize data
///
/// ```
/// # #[cfg(feature = "derive")] {
/// # fn main() -> Result<(), Box<dyn std::error::Error>> {
/// use jomini::{Encoding, JominiDeserialize, Windows1252Encoding, BinaryDeserializer};
/// use serde::Deserialize;
/// use std::{borrow::Cow, collections::HashMap};
///
/// #[derive(Debug, Clone, Deserialize, PartialEq)]
/// pub struct StructA {
///   field1: String,
///   field2: i32
/// }
///
/// #[derive(Debug, Default)]
/// pub struct BinaryTestFlavor;
///
/// impl jomini::binary::BinaryFlavor for BinaryTestFlavor {
///     fn visit_f32(&self, data: [u8; 4]) -> f32 {
///         f32::from_le_bytes(data)
///     }
///
///     fn visit_f64(&self, data: [u8; 8]) -> f64 {
///         f64::from_le_bytes(data)
///     }
/// }
///
/// impl Encoding for BinaryTestFlavor {
///     fn decode<'a>(&self, data: &'a [u8]) -> Cow<'a, str> {
///         Windows1252Encoding::decode(data)
///     }
/// }
///
/// let data = [
///    0x82, 0x2d, 0x01, 0x00, 0x0f, 0x00, 0x03, 0x00, 0x45, 0x4e, 0x47,
///    0x83, 0x2d, 0x01, 0x00, 0x0c, 0x00, 0x59, 0x00, 0x00, 0x00,
/// ];
///
/// let mut map = HashMap::new();
/// map.insert(0x2d82, String::from("field1"));
/// map.insert(0x2d83, String::from("field2"));
///
/// let builder = BinaryDeserializer::builder_flavor(BinaryTestFlavor);
/// let mut deserializer = builder.from_slice(&data[..], &map);
/// let a: StructA = deserializer.deserialize()?;
/// assert_eq!(a, StructA {
///   field1: "ENG".to_string(),
///   field2: 89,
/// });
///
/// # Ok(())
/// # }
/// # }
/// ```
///
/// Build a tweaked binary deserializer
#[derive(Debug)]
pub struct BinaryDeserializerBuilder<F> {
    failed_resolve_strategy: FailedResolveStrategy,
    flavor: F,
    reader_buffer: Option<Vec<u8>>,
}

/// Type alias for the binary deserializer builder for backward compatibility
pub type BinaryDeserializer = BinaryDeserializerBuilder<()>;

impl BinaryDeserializer {
    /// A convenience method to create a binary deserializer with the given flavor
    pub fn builder_flavor<F>(flavor: F) -> BinaryDeserializerBuilder<F>
    where
        F: BinaryFlavor,
    {
        BinaryDeserializerBuilder::with_flavor(flavor)
    }
}

impl<F> BinaryDeserializerBuilder<F>
where
    F: BinaryFlavor,
{
    /// Create a new builder instance
    pub fn with_flavor(flavor: F) -> Self {
        BinaryDeserializerBuilder {
            failed_resolve_strategy: FailedResolveStrategy::Ignore,
            flavor,
            reader_buffer: None,
        }
    }

    /// Set the behavior when a unknown token is encountered
    pub fn on_failed_resolve(&mut self, strategy: FailedResolveStrategy) -> &mut Self {
        self.failed_resolve_strategy = strategy;
        self
    }

    /// Set the reader buffer configuration (unused for slice deserializations)
    pub fn reader_buffer(&mut self, val: Vec<u8>) -> &mut Self {
        self.reader_buffer = Some(val);
        self
    }

    /// Create binary deserializer from reader
    pub fn from_reader<'r, 'res, RES, R>(
        self,
        reader: R,
        resolver: &'res RES,
    ) -> BinaryReaderDeserializer<'r, 'res, RES, F>
    where
        RES: TokenResolver,
        R: Read + 'r,
    {
        let format = FlavorFormat {
            flavor: self.flavor,
            resolver,
            failed_resolve_strategy: self.failed_resolve_strategy,
        };
        let de = match self.reader_buffer {
            Some(buffer) => BinaryFormatDeserializer::from_reader_with_buf(reader, format, buffer),
            None => BinaryFormatDeserializer::from_reader(reader, format),
        };

        BinaryReaderDeserializer { de }
    }

    /// Deserialize value from reader
    pub fn deserialize_reader<RES, T, R>(self, reader: R, resolver: &RES) -> Result<T, Error>
    where
        T: DeserializeOwned,
        RES: TokenResolver,
        R: Read,
    {
        self.from_reader(reader, resolver).deserialize()
    }

    /// Create a binary deserializer from a slice
    pub fn from_slice<'a, 'res: 'a, RES>(
        self,
        data: &'a [u8],
        resolver: &'res RES,
    ) -> OndemandBinaryDeserializer<'a, 'res, RES, F>
    where
        RES: TokenResolver,
    {
        let config = BinaryConfig {
            resolver,
            failed_resolve_strategy: self.failed_resolve_strategy,
            flavor: self.flavor,
        };

        OndemandBinaryDeserializer {
            parser: Lexer::new(data),
            config,
        }
    }

    /// Deserialize value from slice
    pub fn deserialize_slice<'data, 'res: 'data, RES, T>(
        self,
        data: &'data [u8],
        resolver: &'res RES,
    ) -> Result<T, Error>
    where
        T: Deserialize<'data>,
        RES: TokenResolver,
    {
        self.from_slice(data, resolver).deserialize()
    }
}

struct BinaryConfig<'res, RES, F> {
    resolver: &'res RES,
    failed_resolve_strategy: FailedResolveStrategy,
    flavor: F,
}

/// A binary deserializer generic over a [`BinaryFormat`].
///
/// Owns a [`ParserSource`] and a game-specific format. The deserializer handles
/// map, sequence, struct, enum, option, and structural delimiter traversal; the
/// format handles scalar and identifier decoding.
pub struct BinaryFormatDeserializer<'de, F> {
    source: ParserSource<'de>,
    format: F,
}

/// Context passed to [`BinaryFormat`] implementations while decoding values.
///
/// The context exposes the parser source and format state without exposing the
/// deserializer's internal access types. Implementations that consume an
/// opening delimiter should advance the source past `OPEN`, then call
/// [`BinaryFormatContext::visit_open_seq`] to run the format hook and hand the
/// container to the visitor.
pub struct BinaryFormatContext<'a, 'de, F> {
    de: &'a mut BinaryFormatDeserializer<'de, F>,
}

impl<'a, 'de, F> BinaryFormatContext<'a, 'de, F> {
    #[inline]
    pub(crate) fn new(de: &'a mut BinaryFormatDeserializer<'de, F>) -> Self {
        Self { de }
    }

    /// Return the underlying parser source.
    #[inline]
    pub fn source(&mut self) -> &mut ParserSource<'de> {
        &mut self.de.source
    }

    /// Return shared access to the format state.
    #[inline]
    pub fn format(&self) -> &F {
        &self.de.format
    }

    /// Return mutable access to the format state.
    #[inline]
    pub fn format_mut(&mut self) -> &mut F {
        &mut self.de.format
    }

    /// Return mutable access to both the format state and parser source.
    #[inline]
    pub fn parts(&mut self) -> (&mut F, &mut ParserSource<'de>) {
        (&mut self.de.format, &mut self.de.source)
    }
}

impl<'a, 'de, F> BinaryFormatContext<'a, 'de, F>
where
    F: BinaryFormat,
{
    /// Visit a sequence after the caller has consumed the `OPEN` delimiter.
    ///
    /// This method calls [`BinaryFormat::on_open`] before visiting the
    /// sequence, and consumes the closing delimiter when the visitor stops
    /// before the end of the container.
    #[inline]
    pub fn visit_open_seq<V>(&mut self, visitor: V) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        self.de.format.on_open();
        self.de.visit_container_seq(visitor)
    }
}

impl<'de, F> BinaryFormatDeserializer<'de, F> {
    /// Construct a deserializer from an existing parser source and format.
    pub fn from_source(source: ParserSource<'de>, format: F) -> Self {
        Self { source, format }
    }

    /// Construct a deserializer over an in-memory slice.
    pub fn from_slice(data: &'de [u8], format: F) -> Self {
        Self::from_source(ParserSource::from_slice(data), format)
    }

    /// Construct a deserializer over a streaming reader.
    pub fn from_reader<R: Read + 'de>(reader: R, format: F) -> Self {
        Self::from_source(ParserSource::from_reader(reader), format)
    }

    /// Construct a deserializer over a streaming reader with a caller-provided
    /// buffer.
    pub fn from_reader_with_buf<R: Read + 'de>(reader: R, format: F, buffer: Vec<u8>) -> Self {
        Self::from_source(ParserSource::from_reader_with_buf(reader, buffer), format)
    }
}

impl<'de, F: BinaryFormat> BinaryFormatDeserializer<'de, F> {
    /// Deserialize a value from this deserializer.
    pub fn deserialize<T>(&mut self) -> Result<T, Error>
    where
        T: Deserialize<'de>,
    {
        T::deserialize(self)
    }

    #[inline]
    fn peek_lexeme_id(&mut self) -> Result<Option<LexemeId>, Error> {
        Ok(self.source.peek_lexeme_id()?)
    }

    fn maybe_open_container(&mut self) -> Result<bool, Error> {
        match self.peek_lexeme_id()? {
            Some(LexemeId::OPEN) => {
                self.source.take::<2>()?;
                self.format.on_open();
                Ok(true)
            }
            Some(_) => Ok(false),
            None => Err(Error::eof()),
        }
    }

    fn skip_value(&mut self) -> Result<(), Error> {
        let mut cx = BinaryFormatContext::new(self);
        F::skip_value(&mut cx)
    }

    /// Visit the container whose open was read as a sequence.
    fn visit_container_seq<V>(&mut self, visitor: V) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        let mut seq = BinarySeqAccess::new(self);
        match visitor.visit_seq(&mut seq) {
            Ok(value) => {
                seq.finish()?;
                Ok(value)
            }
            Err(err) => {
                let unread = seq.is_unread();
                Err(self.container_failed(err, unread))
            }
        }
    }

    /// Skip a container that a visitor rejected without reading it, as one
    /// for a number does. A caller that recovers from the error, as with a
    /// default, would otherwise read on from inside of the container, and
    /// take its close for that of the object around it.
    #[cold]
    #[inline(never)]
    fn container_failed(&mut self, err: Error, unread: bool) -> Error {
        if !unread {
            return err;
        }

        match self.skip_container() {
            Err(skip) if matches!(skip.kind(), ErrorKind::Io(_) | ErrorKind::BufferTooSmall) => {
                skip
            }
            _ => err,
        }
    }

    /// Skip the rest of the container whose open was read.
    #[cold]
    #[inline(never)]
    fn skip_container(&mut self) -> Result<(), Error> {
        while !self.source.next_lexeme_if(LexemeId::CLOSE)? {
            self.skip_value()?;
        }
        self.format.on_close();
        Ok(())
    }
}

/// A close at the root, which closes nothing. The data before it was misread,
/// so what is read so far can't be trusted to be all of it.
#[cold]
#[inline(never)]
fn root_close(position: usize) -> Error {
    Error::invalid_syntax("unexpected close at the root", position)
}

impl<'de, F> de::Deserializer<'de> for &mut BinaryFormatDeserializer<'de, F>
where
    F: BinaryFormat,
{
    type Error = Error;

    fn deserialize_any<V>(self, _visitor: V) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        Err(Error::deserialize_msg(
            "root deserializer can only work with key value pairs",
        ))
    }

    /// Every root map or struct passes through here, so this is where an I/O
    /// error gets back the reader's full message.
    #[inline]
    fn deserialize_map<V>(self, visitor: V) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        visitor
            .visit_map(BinaryMapAccess::new(&mut *self, true))
            .map_err(|e| e.restore_io(self.source.take_io_error()))
    }

    #[inline]
    fn deserialize_struct<V>(
        self,
        _name: &'static str,
        _fields: &'static [&'static str],
        visitor: V,
    ) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        self.deserialize_map(visitor)
    }

    serde::forward_to_deserialize_any! {
        bool i8 i16 i32 i64 i128 u8 u16 u32 u64 u128 f32 f64 char str string
        bytes byte_buf option unit unit_struct newtype_struct seq tuple
        tuple_struct enum ignored_any identifier
    }
}

struct BinaryValueDeserializer<'a, 'de, F> {
    de: &'a mut BinaryFormatDeserializer<'de, F>,
}

macro_rules! value_method {
    ($name:ident, $format_method:ident) => {
        #[inline]
        fn $name<V>(self, visitor: V) -> Result<V::Value, Error>
        where
            V: Visitor<'de>,
        {
            let mut cx = BinaryFormatContext::new(self.de);
            F::$format_method(&mut cx, visitor)
        }
    };
}

impl<'de, F> de::Deserializer<'de> for BinaryValueDeserializer<'_, 'de, F>
where
    F: BinaryFormat,
{
    type Error = Error;

    value_method!(deserialize_any, deserialize_any);
    value_method!(deserialize_i32, deserialize_i32);
    value_method!(deserialize_u32, deserialize_u32);
    value_method!(deserialize_i64, deserialize_i64);
    value_method!(deserialize_u64, deserialize_u64);
    value_method!(deserialize_f32, deserialize_f32);
    value_method!(deserialize_f64, deserialize_f64);
    value_method!(deserialize_bool, deserialize_bool);
    value_method!(deserialize_str, deserialize_str);
    value_method!(deserialize_identifier, deserialize_identifier);

    #[inline]
    fn deserialize_string<V>(self, visitor: V) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        self.deserialize_str(visitor)
    }

    #[inline]
    fn deserialize_bytes<V>(self, visitor: V) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        let mut cx = BinaryFormatContext::new(self.de);
        F::deserialize_bytes(&mut cx, visitor)
    }

    #[inline]
    fn deserialize_byte_buf<V>(self, visitor: V) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        self.deserialize_bytes(visitor)
    }

    /// A bare identifier token decodes to its raw 16-bit value, enabling the
    /// derive macro's `#[jomini(token = ...)]` fast match.
    #[inline]
    fn deserialize_u16<V>(self, visitor: V) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        if let Some(id) = self.de.peek_lexeme_id()?
            && id.is_id()
        {
            self.de.source.take::<2>()?;
            return visitor.visit_u16(id.0);
        }
        let mut cx = BinaryFormatContext::new(self.de);
        F::deserialize_any(&mut cx, visitor)
    }

    #[inline]
    fn deserialize_map<V>(self, visitor: V) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        if self.de.maybe_open_container()? {
            visitor.visit_map(BinaryMapAccess::new(self.de, false))
        } else {
            let mut cx = BinaryFormatContext::new(self.de);
            F::deserialize_any(&mut cx, visitor)
        }
    }

    #[inline]
    fn deserialize_struct<V>(
        self,
        _name: &'static str,
        _fields: &'static [&'static str],
        visitor: V,
    ) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        self.deserialize_map(visitor)
    }

    #[inline]
    fn deserialize_enum<V>(
        self,
        _name: &'static str,
        _variants: &'static [&'static str],
        visitor: V,
    ) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        visitor.visit_enum(BinaryEnumAccess::new(self.de))
    }

    #[inline]
    fn deserialize_seq<V>(self, visitor: V) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        if self.de.maybe_open_container()? {
            self.de.visit_container_seq(visitor)
        } else {
            let mut cx = BinaryFormatContext::new(self.de);
            F::deserialize_any(&mut cx, visitor)
        }
    }

    #[inline]
    fn deserialize_tuple<V>(self, _len: usize, visitor: V) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        self.deserialize_seq(visitor)
    }

    #[inline]
    fn deserialize_tuple_struct<V>(
        self,
        _name: &'static str,
        _len: usize,
        visitor: V,
    ) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        self.deserialize_seq(visitor)
    }

    #[inline]
    fn deserialize_option<V>(self, visitor: V) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        visitor.visit_some(self)
    }

    #[inline]
    fn deserialize_newtype_struct<V>(
        self,
        _name: &'static str,
        visitor: V,
    ) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        visitor.visit_newtype_struct(self)
    }

    #[inline]
    fn deserialize_ignored_any<V>(self, visitor: V) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        self.de.skip_value()?;
        visitor.visit_unit()
    }

    #[inline]
    fn deserialize_unit<V>(self, visitor: V) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        self.deserialize_ignored_any(visitor)
    }

    #[inline]
    fn deserialize_unit_struct<V>(self, _name: &'static str, visitor: V) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        self.deserialize_ignored_any(visitor)
    }

    serde::forward_to_deserialize_any! {
        i8 i16 i128 u8 u128 char
    }
}

struct BinaryMapAccess<'a, 'de, F> {
    de: &'a mut BinaryFormatDeserializer<'de, F>,
    root: bool,
}

impl<'a, 'de, F> BinaryMapAccess<'a, 'de, F> {
    fn new(de: &'a mut BinaryFormatDeserializer<'de, F>, root: bool) -> Self {
        Self { de, root }
    }
}

impl<'de, F> MapAccess<'de> for BinaryMapAccess<'_, 'de, F>
where
    F: BinaryFormat,
{
    type Error = Error;

    // The access methods are inline, so that the visitor loop of a struct
    // holds the read of each key and value. A call for each key and value took
    // 14% of the time to deserialize an EU5 gamestate.
    #[inline]
    fn next_key_seed<K>(&mut self, seed: K) -> Result<Option<K::Value>, Error>
    where
        K: DeserializeSeed<'de>,
    {
        loop {
            let Some(id) = self.de.peek_lexeme_id()? else {
                return if self.root {
                    Ok(None)
                } else {
                    Err(Error::eof())
                };
            };

            match id {
                LexemeId::CLOSE => {
                    if self.root {
                        return Err(root_close(self.de.source.position()));
                    }

                    // SAFETY: the window holds the id that was peeked.
                    unsafe { self.de.source.advance_unchecked(2) };
                    self.de.format.on_close();
                    return Ok(None);
                }
                LexemeId::OPEN => {
                    // Ghost object
                    // SAFETY: the window holds the id that was peeked.
                    unsafe { self.de.source.advance_unchecked(2) };
                    self.de.format.on_open();
                    self.de.skip_container()?;
                }
                _ => {
                    self.de.format.on_key(id);
                    return seed
                        .deserialize(BinaryValueDeserializer { de: self.de })
                        .map(Some);
                }
            }
        }
    }

    #[inline]
    fn next_value_seed<V>(&mut self, seed: V) -> Result<V::Value, Error>
    where
        V: DeserializeSeed<'de>,
    {
        if self.de.source.next_lexeme_if(LexemeId::EQUAL)? {
            self.de.format.on_equal();
        }
        seed.deserialize(BinaryValueDeserializer { de: self.de })
    }
}

struct BinarySeqAccess<'a, 'de, F> {
    de: &'a mut BinaryFormatDeserializer<'de, F>,
    hit_end: bool,

    /// The number of elements that were read, with one whose read failed.
    elements_read: usize,
}

impl<'a, 'de, F> BinarySeqAccess<'a, 'de, F> {
    fn new(de: &'a mut BinaryFormatDeserializer<'de, F>) -> Self {
        Self {
            de,
            hit_end: false,
            elements_read: 0,
        }
    }

    /// Whether the open is all that was read of the container.
    fn is_unread(&self) -> bool {
        self.elements_read == 0 && !self.hit_end
    }

    fn finish(self) -> Result<(), Error>
    where
        F: BinaryFormat,
    {
        if self.hit_end {
            return Ok(());
        }

        match self.de.peek_lexeme_id()? {
            Some(LexemeId::CLOSE) => {
                // SAFETY: the window holds the id that was peeked.
                unsafe { self.de.source.advance_unchecked(2) };
                self.de.format.on_close();
                Ok(())
            }
            Some(_) => Err(<Error as de::Error>::invalid_length(
                self.elements_read,
                &"end of sequence",
            )),
            None => Err(Error::eof()),
        }
    }
}

impl<'de, F> SeqAccess<'de> for BinarySeqAccess<'_, 'de, F>
where
    F: BinaryFormat,
{
    type Error = Error;

    #[inline]
    fn next_element_seed<T>(&mut self, seed: T) -> Result<Option<T::Value>, Error>
    where
        T: DeserializeSeed<'de>,
    {
        let Some(id) = self.de.peek_lexeme_id()? else {
            return Err(Error::eof());
        };

        if id == LexemeId::CLOSE {
            // SAFETY: the window holds the id that was peeked.
            unsafe { self.de.source.advance_unchecked(2) };
            self.de.format.on_close();
            self.hit_end = true;
            return Ok(None);
        }

        if id == LexemeId::EQUAL {
            // SAFETY: the window holds the id that was peeked.
            unsafe { self.de.source.advance_unchecked(2) };
            self.de.format.on_equal();
        }

        self.elements_read += 1;
        seed.deserialize(BinaryValueDeserializer { de: self.de })
            .map(Some)
    }
}

struct BinaryEnumAccess<'a, 'de, F> {
    de: &'a mut BinaryFormatDeserializer<'de, F>,
}

impl<'a, 'de, F> BinaryEnumAccess<'a, 'de, F> {
    fn new(de: &'a mut BinaryFormatDeserializer<'de, F>) -> Self {
        Self { de }
    }
}

impl<'de, F> de::EnumAccess<'de> for BinaryEnumAccess<'_, 'de, F>
where
    F: BinaryFormat,
{
    type Error = Error;
    type Variant = Self;

    fn variant_seed<V>(self, seed: V) -> Result<(V::Value, Self), Error>
    where
        V: DeserializeSeed<'de>,
    {
        let variant = seed.deserialize(BinaryValueDeserializer { de: self.de })?;
        Ok((variant, self))
    }
}

impl<'de, F> de::VariantAccess<'de> for BinaryEnumAccess<'_, 'de, F>
where
    F: BinaryFormat,
{
    type Error = Error;

    fn unit_variant(self) -> Result<(), Error> {
        Ok(())
    }

    fn newtype_variant_seed<T>(self, _seed: T) -> Result<T::Value, Error>
    where
        T: DeserializeSeed<'de>,
    {
        Err(Error::deserialize_msg(
            "unsupported enum deserialization. Please file issue",
        ))
    }

    fn tuple_variant<V>(self, _len: usize, _visitor: V) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        Err(Error::deserialize_msg(
            "unsupported enum deserialization. Please file issue",
        ))
    }

    fn struct_variant<V>(
        self,
        _fields: &'static [&'static str],
        _visitor: V,
    ) -> Result<V::Value, Error>
    where
        V: Visitor<'de>,
    {
        Err(Error::deserialize_msg(
            "unsupported enum deserialization. Please file issue",
        ))
    }
}

#[cfg(all(test, feature = "derive"))]
mod tests {
    use super::*;
    use crate::binary::Token;
    use crate::common::{Date, DateHour};
    use crate::{Encoding, Scalar, Windows1252Encoding};
    use jomini_derive::JominiDeserialize;
    use rstest::rstest;
    use serde::{Deserialize, de::Deserializer};
    use std::{collections::HashMap, fmt, marker::PhantomData};

    /// The eu4 binary flavor
    #[derive(Debug, Default)]
    pub struct Eu4Flavor(Windows1252Encoding);

    impl Eu4Flavor {
        /// Creates a new eu4 flavor
        pub fn new() -> Self {
            Eu4Flavor(Windows1252Encoding::new())
        }
    }

    impl Encoding for Eu4Flavor {
        fn decode<'a>(&self, data: &'a [u8]) -> std::borrow::Cow<'a, str> {
            self.0.decode(data)
        }
    }

    impl BinaryFlavor for Eu4Flavor {
        fn visit_f32(&self, data: [u8; 4]) -> f32 {
            // First encoding is an i32 that has a fixed point offset of 3 decimal digits
            i32::from_le_bytes(data) as f32 / 1000.0
        }

        fn visit_f64(&self, data: [u8; 8]) -> f64 {
            // Second encoding is Q49.15 with 5 fractional digits
            // https://en.wikipedia.org/wiki/Q_(number_format)
            let val = i64::from_le_bytes(data) as f64 / 32768.0;
            (val * 10_0000.0).round() / 10_0000.0
        }
    }

    #[derive(Debug, Default)]
    pub struct Eu5Flavor(Windows1252Encoding);

    impl Encoding for Eu5Flavor {
        fn decode<'a>(&self, data: &'a [u8]) -> std::borrow::Cow<'a, str> {
            self.0.decode(data)
        }
    }

    impl BinaryFlavor for Eu5Flavor {
        fn visit_f32(&self, data: [u8; 4]) -> f32 {
            f32::from_le_bytes(data)
        }

        fn visit_f64(&self, data: [u8; 8]) -> f64 {
            i64::from_le_bytes(data) as f64 / 100_000.0
        }
    }

    fn eu5_builder() -> BinaryDeserializerBuilder<Eu5Flavor> {
        BinaryDeserializerBuilder::with_flavor(Eu5Flavor::default())
    }

    fn eu5_owned<RES, T>(data: &[u8], resolver: &RES) -> Result<T, Error>
    where
        T: DeserializeOwned + PartialEq + std::fmt::Debug,
        RES: TokenResolver,
    {
        let res = eu5_builder().deserialize_slice(data, resolver)?;
        let res2 = eu5_builder().deserialize_reader(data, resolver)?;
        assert_eq!(res, res2);
        Ok(res)
    }

    fn eu4_builder() -> BinaryDeserializerBuilder<Eu4Flavor> {
        BinaryDeserializerBuilder::with_flavor(Eu4Flavor::new())
    }

    fn from_slice<'a, 'res: 'a, RES, T>(data: &'a [u8], resolver: &'res RES) -> Result<T, Error>
    where
        T: Deserialize<'a> + PartialEq + std::fmt::Debug,
        RES: TokenResolver,
    {
        eu4_builder().deserialize_slice(data, resolver)
    }

    fn from_owned<'a, 'res: 'a, RES, T>(data: &'a [u8], resolver: &'res RES) -> Result<T, Error>
    where
        T: DeserializeOwned + PartialEq + std::fmt::Debug,
        RES: TokenResolver,
    {
        let res = from_slice(data, resolver).unwrap();
        let reader: T = eu4_builder().deserialize_reader(data, resolver).unwrap();
        assert_eq!(reader, res);
        Ok(res)
    }

    #[test]
    fn test_single_field() {
        let data = [
            0x82, 0x2d, 0x01, 0x00, 0x0f, 0x00, 0x03, 0x00, 0x45, 0x4e, 0x47,
        ];

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyStruct {
            field1: String,
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                field1: "ENG".to_string()
            }
        );
    }

    #[test]
    fn test_empty_string_token() {
        // EU5 game-rule lists begin with an empty-string element encoded as the
        // zero-payload lexeme 0x0d42, followed by lookup-resolved strings. This
        // previously failed with UnknownToken { token_id: 3394 }.
        struct EmptyStringResolver;
        impl TokenResolver for EmptyStringResolver {
            fn resolve(&self, token: u16) -> Option<&str> {
                match token {
                    0x2d82 => Some("field1"),
                    _ => None,
                }
            }

            fn lookup(&self, index: u32) -> Option<&str> {
                match index {
                    1 => Some("hello"),
                    _ => None,
                }
            }
        }

        // field1 = { "" <lookup 1> }
        let data = [
            0x82, 0x2d, // id 0x2d82 -> "field1"
            0x01, 0x00, // EQUAL
            0x03, 0x00, // OPEN
            0x42, 0x0d, // EMPTY_STRING (no payload)
            0x41, 0x0d, 0x01, 0x00, 0x00, // LOOKUP_U24(1) -> "hello"
            0x04, 0x00, // CLOSE
        ];

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyStruct {
            field1: Vec<String>,
        }

        // eu5_owned exercises both the on-demand (slice) and reader deserializers
        // and asserts they agree.
        let actual: MyStruct = eu5_owned(&data[..], &EmptyStringResolver).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                field1: vec![String::new(), String::from("hello")],
            }
        );
    }

    #[test]
    fn test_lookup_u32_and_alt_tokens() {
        // EU5-only lookup widths: LOOKUP_U32 (0x0d3f), LOOKUP_U24_ALT (0x0d45),
        // and LOOKUP_U32_ALT (0x0d46).
        struct LookupResolver;
        impl TokenResolver for LookupResolver {
            fn resolve(&self, token: u16) -> Option<&str> {
                match token {
                    0x2d82 => Some("field1"),
                    _ => None,
                }
            }

            fn lookup(&self, index: u32) -> Option<&str> {
                match index {
                    1 => Some("a"),
                    2 => Some("b"),
                    3 => Some("c"),
                    _ => None,
                }
            }
        }

        // field1 = { <u32 1> <u24_alt 2> <u32_alt 3> }
        let data = [
            0x82, 0x2d, // id 0x2d82 -> "field1"
            0x01, 0x00, // EQUAL
            0x03, 0x00, // OPEN
            0x3f, 0x0d, 0x01, 0x00, 0x00, 0x00, // LOOKUP_U32(1) -> "a"
            0x45, 0x0d, 0x02, 0x00, 0x00, // LOOKUP_U24_ALT(2) -> "b"
            0x46, 0x0d, 0x03, 0x00, 0x00, 0x00, // LOOKUP_U32_ALT(3) -> "c"
            0x04, 0x00, // CLOSE
        ];

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyStruct {
            field1: Vec<String>,
        }

        let actual: MyStruct = eu5_owned(&data[..], &LookupResolver).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                field1: vec![String::from("a"), String::from("b"), String::from("c")],
            }
        );
    }

    #[test]
    fn test_sav03_lookup_and_string_tokens() {
        struct LookupResolver;
        impl TokenResolver for LookupResolver {
            fn resolve(&self, token: u16) -> Option<&str> {
                match token {
                    0x2d82 => Some("field1"),
                    _ => None,
                }
            }

            fn lookup(&self, index: u32) -> Option<&str> {
                match index {
                    1 => Some("a"),
                    2 => Some("b"),
                    3 => Some("c"),
                    4 => Some("d"),
                    _ => None,
                }
            }
        }

        // field1 = { <SAV03 lookup 1..4> <SAV03 string "dynamic"> }
        let data = [
            0x82, 0x2d, // id 0x2d82 -> "field1"
            0x01, 0x00, // EQUAL
            0x03, 0x00, // OPEN
            0x5a, 0x0d, 0x01, // LOOKUP_U8_SAV03(1) -> "a"
            0x5b, 0x0d, 0x02, 0x00, // LOOKUP_U16_SAV03(2) -> "b"
            0x5c, 0x0d, 0x03, 0x00, 0x00, // LOOKUP_U24_SAV03(3) -> "c"
            0x5d, 0x0d, 0x04, 0x00, 0x00, 0x00, // LOOKUP_U32_SAV03(4) -> "d"
            0x5e, 0x0d, 0x07, 0x00, b'd', b'y', b'n', b'a', b'm', b'i', b'c', 0x04,
            0x00, // CLOSE
        ];

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyStruct {
            field1: Vec<String>,
        }

        let actual: MyStruct = eu5_owned(&data[..], &LookupResolver).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                field1: vec![
                    String::from("a"),
                    String::from("b"),
                    String::from("c"),
                    String::from("d"),
                    String::from("dynamic"),
                ],
            }
        );
    }

    #[test]
    fn test_borrowed_field() {
        let data = [
            0x82, 0x2d, 0x01, 0x00, 0x0f, 0x00, 0x03, 0x00, 0x45, 0x4e, 0x47,
        ];

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyStruct<'a> {
            field1: &'a str,
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));

        let actual: MyStruct = from_slice(&data[..], &map).unwrap();
        assert_eq!(actual, MyStruct { field1: "ENG" });
    }

    #[test]
    fn test_cow_field() {
        let data = [
            0x82, 0x2d, 0x01, 0x00, 0x0f, 0x00, 0x03, 0x00, 0x45, 0x4e, 0x47,
        ];

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyStruct<'a> {
            field1: Cow<'a, str>,
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));

        let actual: MyStruct = from_slice(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                field1: Cow::Borrowed("ENG"),
            }
        );
    }

    #[test]
    fn test_false_event() {
        let data = [0x82, 0x2d, 0x01, 0x00, 0x4c, 0x28];

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyStruct {
            field1: String,
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));
        map.insert(0x284c, String::from("no"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                field1: "no".to_string()
            }
        );
    }

    #[test]
    fn test_i32_event() {
        let data = [0x82, 0x2d, 0x01, 0x00, 0x0c, 0x00, 0x59, 0x00, 0x00, 0x00];

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyStruct {
            field1: i32,
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(actual, MyStruct { field1: 89 });
    }

    #[test]
    fn test_u32_event() {
        let data = [0x82, 0x2d, 0x01, 0x00, 0x14, 0x00, 0x59, 0x00, 0x00, 0x00];

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyStruct {
            field1: u32,
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(actual, MyStruct { field1: 89 });
    }

    #[test]
    fn test_u64_event() {
        let data = [
            0x6b, 0x32, 0x01, 0x00, 0x9c, 0x02, 0x80, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
        ];

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyStruct {
            field1: u64,
        }

        let mut map = HashMap::new();
        map.insert(0x326b, String::from("field1"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(actual, MyStruct { field1: 128 });
    }

    #[test]
    fn test_i64_event() {
        let data = [
            0x6b, 0x32, 0x01, 0x00, 0x17, 0x03, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
        ];

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyStruct {
            field1: i64,
        }

        let mut map = HashMap::new();
        map.insert(0x326b, String::from("field1"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(actual, MyStruct { field1: -1 });
    }

    #[test]
    fn test_f32_event() {
        let data = [0x82, 0x2d, 0x01, 0x00, 0x0d, 0x00, 0x17, 0x00, 0x00, 0x00];

        #[derive(Deserialize, PartialEq, Debug)]
        struct MyStruct {
            field1: f32,
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(actual, MyStruct { field1: 0.023 });
    }

    #[test]
    fn test_q16_event() {
        let data = [
            0x82, 0x2d, 0x01, 0x00, 0x67, 0x01, 0xc7, 0xe4, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
        ];

        #[derive(Deserialize, PartialEq, Debug)]
        struct MyStruct {
            field1: f32,
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(actual, MyStruct { field1: 1.78732 });
    }

    #[test]
    fn test_string1_event() {
        let data = [
            0x82, 0x2d, 0x01, 0x00, 0x0f, 0x00, 0x03, 0x00, 0x45, 0x4e, 0x47,
        ];

        #[derive(Deserialize, PartialEq, Debug)]
        struct MyStruct {
            field1: String,
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                field1: String::from("ENG"),
            }
        );
    }

    #[test]
    fn test_string2_event() {
        let data = [
            0x82, 0x2d, 0x01, 0x00, 0x17, 0x00, 0x03, 0x00, 0x45, 0x4e, 0x47,
        ];

        #[derive(Deserialize, PartialEq, Debug)]
        struct MyStruct {
            field1: String,
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                field1: String::from("ENG"),
            }
        );
    }

    #[test]
    fn test_date_field() {
        let data = [0x82, 0x2d, 0x01, 0x00, 0x0c, 0x00, 0xe0, 0x47, 0x5c, 0x03];

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyStruct {
            field1: Date,
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                field1: Date::from_ymd(1436, 1, 1)
            }
        );
    }

    #[test]
    fn test_datehour_field() {
        let data = [0x82, 0x2d, 0x01, 0x00, 0x0c, 0x00, 0x4b, 0x1d, 0x9f, 0x03];

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyStruct {
            field1: DateHour,
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                field1: DateHour::from_ymdh(1936, 1, 1, 12)
            }
        );
    }

    #[test]
    fn test_token_visit() {
        let data = [
            0x82, 0x2d, 0x01, 0x00, 0x17, 0x00, 0x03, 0x00, 0x45, 0x4e, 0x47,
        ];

        #[derive(JominiDeserialize, PartialEq, Debug)]
        struct MyStruct {
            #[jomini(token = 0x2d82)]
            field1: String,
        }

        struct NullResolver;
        impl TokenResolver for NullResolver {
            fn resolve(&self, _token: u16) -> Option<&str> {
                None
            }
        }

        let actual: MyStruct = from_owned(&data[..], &NullResolver).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                field1: String::from("ENG"),
            }
        );
    }

    #[test]
    fn test_multiple_top_level_events() {
        let data = [
            0x82, 0x2d, 0x01, 0x00, 0x4b, 0x28, 0x4d, 0x28, 0x01, 0x00, 0x4c, 0x28,
        ];

        #[derive(Deserialize, PartialEq, Debug)]
        struct MyStruct {
            field1: String,
            field2: String,
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));
        map.insert(0x284d, String::from("field2"));
        map.insert(0x284c, String::from("yes"));
        map.insert(0x284b, String::from("no"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                field1: String::from("no"),
                field2: String::from("yes"),
            }
        );
    }

    #[test]
    fn test_string_array() {
        let data = [
            0xe1, 0x2e, 0x01, 0x00, 0x03, 0x00, 0x0f, 0x00, 0x0a, 0x00, 0x41, 0x72, 0x74, 0x20,
            0x6f, 0x66, 0x20, 0x57, 0x61, 0x72, 0x0f, 0x00, 0x14, 0x00, 0x43, 0x6f, 0x6e, 0x71,
            0x75, 0x65, 0x73, 0x74, 0x20, 0x6f, 0x66, 0x20, 0x50, 0x61, 0x72, 0x61, 0x64, 0x69,
            0x73, 0x65, 0x0f, 0x00, 0x0b, 0x00, 0x52, 0x65, 0x73, 0x20, 0x50, 0x75, 0x62, 0x6c,
            0x69, 0x63, 0x61, 0x0f, 0x00, 0x11, 0x00, 0x57, 0x65, 0x61, 0x6c, 0x74, 0x68, 0x20,
            0x6f, 0x66, 0x20, 0x4e, 0x61, 0x74, 0x69, 0x6f, 0x6e, 0x73, 0x04, 0x00,
        ];

        #[derive(Deserialize, PartialEq, Debug)]
        struct MyStruct {
            dlc_enabled: Vec<String>,
        }

        let mut map = HashMap::new();
        map.insert(0x2ee1, String::from("dlc_enabled"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                dlc_enabled: vec![
                    String::from("Art of War"),
                    String::from("Conquest of Paradise"),
                    String::from("Res Publica"),
                    String::from("Wealth of Nations"),
                ],
            }
        );
    }

    #[test]
    fn test_array_deserialization() {
        let data = [
            0xe1, 0x2e, 0x01, 0x00, 0x03, 0x00, 0x0f, 0x00, 0x0a, 0x00, 0x41, 0x72, 0x74, 0x20,
            0x6f, 0x66, 0x20, 0x57, 0x61, 0x72, 0x0f, 0x00, 0x14, 0x00, 0x43, 0x6f, 0x6e, 0x71,
            0x75, 0x65, 0x73, 0x74, 0x20, 0x6f, 0x66, 0x20, 0x50, 0x61, 0x72, 0x61, 0x64, 0x69,
            0x73, 0x65, 0x0f, 0x00, 0x0b, 0x00, 0x52, 0x65, 0x73, 0x20, 0x50, 0x75, 0x62, 0x6c,
            0x69, 0x63, 0x61, 0x0f, 0x00, 0x11, 0x00, 0x57, 0x65, 0x61, 0x6c, 0x74, 0x68, 0x20,
            0x6f, 0x66, 0x20, 0x4e, 0x61, 0x74, 0x69, 0x6f, 0x6e, 0x73, 0x04, 0x00, 0x82, 0x2d,
            0x01, 0x00, 0x0e, 0x00, 0x00,
        ];

        #[derive(Deserialize, PartialEq, Debug)]
        struct MyStruct {
            dlc_enabled: [String; 4],
            field1: bool,
        }

        let mut map = HashMap::new();
        map.insert(0x2ee1, String::from("dlc_enabled"));
        map.insert(0x2d82, String::from("field1"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                dlc_enabled: [
                    String::from("Art of War"),
                    String::from("Conquest of Paradise"),
                    String::from("Res Publica"),
                    String::from("Wealth of Nations"),
                ],
                field1: false,
            }
        );
    }

    #[test]
    fn test_nested_object() {
        let data = [
            0xc9, 0x2e, 0x01, 0x00, 0x03, 0x00, 0xe2, 0x28, 0x01, 0x00, 0x0c, 0x00, 0x01, 0x00,
            0x00, 0x00, 0xe3, 0x28, 0x01, 0x00, 0x0c, 0x00, 0x0b, 0x00, 0x00, 0x00, 0xc7, 0x2e,
            0x01, 0x00, 0x0c, 0x00, 0x04, 0x00, 0x00, 0x00, 0xc8, 0x2e, 0x01, 0x00, 0x0c, 0x00,
            0x00, 0x00, 0x00, 0x00, 0x04, 0x00,
        ];

        #[derive(Deserialize, PartialEq, Debug)]
        struct MyStruct {
            savegame_version: Version,
        }

        #[derive(Deserialize, PartialEq, Debug)]
        struct Version {
            first: i32,
            second: i32,
            third: i32,
            fourth: i32,
        }

        let mut map = HashMap::new();
        map.insert(0x2ec9, String::from("savegame_version"));
        map.insert(0x28e2, String::from("first"));
        map.insert(0x28e3, String::from("second"));
        map.insert(0x2ec7, String::from("third"));
        map.insert(0x2ec8, String::from("fourth"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                savegame_version: Version {
                    first: 1,
                    second: 11,
                    third: 4,
                    fourth: 0,
                }
            }
        );
    }

    #[test]
    fn test_empty_object() {
        let data = [
            0xc9, 0x2e, 0x01, 0x00, 0x03, 0x00, 0xe2, 0x28, 0x01, 0x00, 0x0c, 0x00, 0x01, 0x00,
            0x00, 0x00, 0x03, 0x00, 0x04, 0x00, 0xe3, 0x28, 0x01, 0x00, 0x0c, 0x00, 0x0b, 0x00,
            0x00, 0x00, 0xc7, 0x2e, 0x01, 0x00, 0x0c, 0x00, 0x04, 0x00, 0x00, 0x00, 0xc8, 0x2e,
            0x01, 0x00, 0x0c, 0x00, 0x00, 0x00, 0x00, 0x00, 0x04, 0x00,
        ];

        #[derive(Deserialize, PartialEq, Debug)]
        struct MyStruct {
            savegame_version: Version,
        }

        #[derive(Deserialize, PartialEq, Debug)]
        struct Version {
            first: i32,
            second: i32,
            third: i32,
            fourth: i32,
        }

        let mut map = HashMap::new();
        map.insert(0x2ec9, String::from("savegame_version"));
        map.insert(0x28e2, String::from("first"));
        map.insert(0x28e3, String::from("second"));
        map.insert(0x2ec7, String::from("third"));
        map.insert(0x2ec8, String::from("fourth"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                savegame_version: Version {
                    first: 1,
                    second: 11,
                    third: 4,
                    fourth: 0,
                }
            }
        );
    }

    #[test]
    fn test_trailing_empty_object() {
        let data = [
            0xc9, 0x2e, 0x01, 0x00, 0x03, 0x00, 0xe2, 0x28, 0x01, 0x00, 0x0c, 0x00, 0x01, 0x00,
            0x00, 0x00, 0x03, 0x00, 0x04, 0x00, 0x04, 0x00,
        ];

        #[derive(Deserialize, PartialEq, Debug)]
        struct MyStruct {
            savegame_version: Version,
        }

        #[derive(Deserialize, PartialEq, Debug)]
        struct Version {
            first: i32,
        }

        let mut map = HashMap::new();
        map.insert(0x2ec9, String::from("savegame_version"));
        map.insert(0x28e2, String::from("first"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                savegame_version: Version { first: 1 }
            }
        );
    }

    #[test]
    fn test_numerical_identifiers() {
        let data = [
            0x0c, 0x00, 0x59, 0x00, 0x00, 0x00, 0x01, 0x00, 0x0c, 0x00, 0x1e, 0x00, 0x00, 0x00,
        ];

        let map: HashMap<u16, String> = HashMap::new();
        let actual: HashMap<i32, i32> = from_owned(&data[..], &map).unwrap();
        assert_eq!(actual.len(), 1);
        assert_eq!(actual.get(&89), Some(&30));
    }

    #[test]
    fn test_string_keys() {
        let mut data = vec![0xcc, 0x29, 0x01, 0x00, 0x03, 0x00, 0x0f, 0x00, 0x11, 0x00];
        data.extend_from_slice(b"schools_initiated");
        data.extend_from_slice(&[0x01, 0x00, 0x0f, 0x00, 0x0b, 0x00]);
        data.extend_from_slice(b"1444.11.11\n");
        data.extend_from_slice(&0x0004u16.to_le_bytes());

        #[derive(Deserialize, PartialEq, Debug)]
        struct MyStruct {
            flags: HashMap<String, String>,
        }

        let mut map = HashMap::new();
        map.insert(0x29cc, String::from("flags"));

        let mut expected_map = HashMap::new();
        expected_map.insert(
            String::from("schools_initiated"),
            String::from("1444.11.11"),
        );

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                flags: expected_map
            }
        )
    }

    #[test]
    fn test_binary_strings_keep_backslashes() {
        let mut data = vec![0xcc, 0x29, 0x01, 0x00, 0x03, 0x00, 0x0f, 0x00, 0x11, 0x00];
        data.extend_from_slice(b"schools_initiated");
        data.extend_from_slice(&[0x01, 0x00, 0x0f, 0x00, 0x16, 0x00]);
        data.extend_from_slice(br#"Joe \"Captain\" Rogers"#);
        data.extend_from_slice(&0x0004u16.to_le_bytes());

        #[derive(Deserialize, PartialEq, Debug)]
        struct MyStruct {
            flags: HashMap<String, String>,
        }

        let mut map = HashMap::new();
        map.insert(0x29cc, String::from("flags"));

        let mut expected_map = HashMap::new();
        expected_map.insert(
            String::from("schools_initiated"),
            String::from(r#"Joe \"Captain\" Rogers"#),
        );

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                flags: expected_map
            }
        )
    }

    #[test]
    fn test_no_equal_object() {
        let data = [
            0xf1, 0x36, 0x03, 0x00, 0xe1, 0x00, 0x01, 0x00, 0xbe, 0x28, 0x04, 0x00,
        ];

        #[derive(Deserialize, PartialEq, Debug)]
        struct MyStruct {
            map_area_data: MapData,
        }

        #[derive(Deserialize, PartialEq, Debug)]
        struct MapData {
            #[serde(alias = "type")]
            _type: String,
        }

        let mut map = HashMap::new();
        map.insert(0x36f1, String::from("map_area_data"));
        map.insert(0x00e1, String::from("type"));
        map.insert(0x28be, String::from("general"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                map_area_data: MapData {
                    _type: String::from("general"),
                }
            }
        );
    }

    #[test]
    fn test_empty_array() {
        let data = [0xe1, 0x00, 0x01, 0x00, 0x03, 0x00, 0x04, 0x00];

        #[derive(Deserialize, PartialEq, Debug)]
        struct MyStruct {
            #[serde(alias = "type")]
            _type: Vec<String>,
        }

        let mut map = HashMap::new();
        map.insert(0x00e1, String::from("type"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(actual, MyStruct { _type: vec![] });
    }

    #[test]
    fn test_array_of_objects() {
        let data = [
            0x63, 0x28, 0x01, 0x00, 0x03, 0x00, 0x03, 0x00, 0xf1, 0x36, 0x01, 0x00, 0x4b, 0x28,
            0x04, 0x00, 0x03, 0x00, 0xf1, 0x36, 0x01, 0x00, 0x4c, 0x28, 0x04, 0x00, 0x04, 0x00,
        ];

        #[derive(Deserialize, PartialEq, Debug)]
        struct MyStruct {
            technology_group: Vec<Data>,
        }

        #[derive(Deserialize, PartialEq, Debug)]
        struct Data {
            map_area_data: String,
        }

        let mut map = HashMap::new();
        map.insert(0x2863, String::from("technology_group"));
        map.insert(0x36f1, String::from("map_area_data"));
        map.insert(0x284c, String::from("yes"));
        map.insert(0x284b, String::from("no"));

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                technology_group: vec![
                    Data {
                        map_area_data: String::from("no")
                    },
                    Data {
                        map_area_data: String::from("yes")
                    }
                ]
            }
        );
    }

    #[test]
    fn test_skip_unwanted() {
        let data = [
            0x63, 0x28, 0x01, 0x00, 0x03, 0x00, 0x03, 0x00, 0xf1, 0x36, 0x01, 0x00, 0x4b, 0x28,
            0x04, 0x00, 0x03, 0x00, 0xf1, 0x36, 0x01, 0x00, 0x4b, 0x28, 0x04, 0x00, 0x04, 0x00,
            0x6b, 0x32, 0x01, 0x00, 0x9c, 0x02, 0x80, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
        ];

        let mut map = HashMap::new();
        map.insert(0x326b, String::from("field1"));
        map.insert(0x2863, String::from("technology_group"));
        map.insert(0x36f1, String::from("map_area_data"));
        map.insert(0x284c, String::from("yes"));
        map.insert(0x284b, String::from("no"));

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyStruct {
            field1: u64,
        }

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(actual, MyStruct { field1: 128 });
    }

    #[test]
    fn test_consecutive_fields() {
        let data = [
            0x82, 0x2d, 0x01, 0x00, 0x14, 0x00, 0x59, 0x00, 0x00, 0x00, 0x82, 0x2d, 0x01, 0x00,
            0x14, 0x00, 0x5a, 0x00, 0x00, 0x00, 0xe3, 0x28, 0x01, 0x00, 0x0c, 0x00, 0x0b, 0x00,
            0x00, 0x00,
        ];

        #[derive(JominiDeserialize, PartialEq, Eq, Debug)]
        struct MyStruct {
            #[jomini(duplicated)]
            field1: Vec<u32>,
            second: i32,
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, "field1");
        map.insert(0x28e3, "second");

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                field1: vec![89, 90],
                second: 11
            }
        );
    }

    #[test]
    fn test_error_unresolved_field() {
        let data = [
            0x82, 0x2d, 0x01, 0x00, 0x0f, 0x00, 0x03, 0x00, 0x45, 0x4e, 0x47,
        ];

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyStruct {
            field1: Option<String>,
        }

        let map: HashMap<u16, String> = HashMap::new();
        let mut builder = eu4_builder();
        builder.on_failed_resolve(FailedResolveStrategy::Error);
        let actual: Result<MyStruct, _> = builder.from_slice(&data[..], &map).deserialize();
        assert!(actual.is_err());
    }

    #[test]
    fn test_stringify_unresolved_field() {
        let data = [
            0x82, 0x2d, 0x01, 0x00, 0x0f, 0x00, 0x03, 0x00, 0x45, 0x4e, 0x47,
        ];

        let map: HashMap<u16, String> = HashMap::new();
        let mut builder = eu4_builder();
        builder.on_failed_resolve(FailedResolveStrategy::Stringify);

        let actual: HashMap<String, &str> = builder.deserialize_slice(&data[..], &map).unwrap();
        let mut expected = HashMap::new();
        expected.insert(String::from("0x2d82"), "ENG");
        assert_eq!(expected, actual);
    }

    #[test]
    fn test_optional_field() {
        let data = [
            0x82, 0x2d, 0x01, 0x00, 0x0f, 0x00, 0x03, 0x00, 0x45, 0x4e, 0x47,
        ];

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyStruct {
            field1: Option<String>,
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, "field1");

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                field1: Some("ENG".to_string())
            }
        );
    }

    #[test]
    fn test_enum_field() {
        let data = [
            0x82, 0x2d, 0x01, 0x00, 0x0f, 0x00, 0x07, 0x00, 0x67, 0x65, 0x6e, 0x65, 0x72, 0x61,
            0x6c,
        ];

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyStruct {
            field1: MyEnum,
        }

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        #[serde(rename_all = "camelCase")]
        enum MyEnum {
            General,
            Admiral,
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, "field1");

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                field1: MyEnum::General,
            }
        );
    }

    #[test]
    fn test_deserialize_untagged_enum() {
        let data = [
            0x5e, 0x2e, 0x01, 0x00, 0x03, 0x00, 0x0c, 0x00, 0x01, 0x00, 0x00, 0x00, 0x01, 0x00,
            0x65, 0x01, 0x0c, 0x00, 0x02, 0x00, 0x00, 0x00, 0x01, 0x00, 0x03, 0x00, 0x1b, 0x00,
            0x01, 0x00, 0x0f, 0x00, 0x04, 0x00, 0x64, 0x79, 0x6e, 0x6e, 0x0e, 0x28, 0x01, 0x00,
            0x0c, 0x00, 0x01, 0x00, 0x00, 0x00, 0x04, 0x00, 0x04, 0x00,
        ];

        #[derive(Deserialize, Debug, PartialEq)]
        struct MyStruct {
            dynasty_house: HashMap<i32, MaybeObject<DynastyHouse>>,
        }

        #[derive(Debug, Clone, PartialEq)]
        enum MaybeObject<T> {
            Text(String),
            Object(T),
        }

        impl<'de, T> Deserialize<'de> for MaybeObject<T>
        where
            T: Deserialize<'de>,
        {
            fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
            where
                D: Deserializer<'de>,
            {
                struct MaybeObjectVisitor<T1> {
                    marker: PhantomData<T1>,
                }

                impl<'de, T1> de::Visitor<'de> for MaybeObjectVisitor<T1>
                where
                    T1: Deserialize<'de>,
                {
                    type Value = MaybeObject<T1>;

                    fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
                        formatter.write_str("an object or string")
                    }

                    fn visit_str<E>(self, v: &str) -> Result<Self::Value, E>
                    where
                        E: de::Error,
                    {
                        Ok(MaybeObject::Text(String::from(v)))
                    }

                    fn visit_map<A>(self, map: A) -> Result<Self::Value, A::Error>
                    where
                        A: de::MapAccess<'de>,
                    {
                        let mvd = de::value::MapAccessDeserializer::new(map);
                        let result = T1::deserialize(mvd)?;
                        Ok(MaybeObject::Object(result))
                    }
                }

                deserializer.deserialize_map(MaybeObjectVisitor {
                    marker: PhantomData,
                })
            }
        }

        #[derive(Debug, Deserialize, Clone, PartialEq)]
        struct DynastyHouse {
            name: String,
            dynasty: i32,
        }

        let expected = HashMap::from([
            (1, MaybeObject::Text(String::from("none"))),
            (
                2,
                MaybeObject::Object(DynastyHouse {
                    name: String::from("dynn"),
                    dynasty: 1,
                }),
            ),
        ]);

        let mut map = HashMap::new();
        map.insert(0x2e5e, "dynasty_house");
        map.insert(0x280e, "dynasty");
        map.insert(0x1b, "name");
        map.insert(0x165, "none");

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                dynasty_house: expected
            }
        );
    }

    #[test]
    fn test_tuple_struct_field() {
        let data = [
            0x82, 0x2d, 0x01, 0x00, 0x03, 0x00, 0x0f, 0x00, 0x03, 0x00, 0x45, 0x4e, 0x47, 0x0f,
            0x00, 0x03, 0x00, 0x4f, 0x4e, 0x47, 0x04, 0x00,
        ];

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyStruct {
            field1: MyFlags,
        }

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyFlags(String, String);

        let mut map = HashMap::new();
        map.insert(0x2d82, "field1");

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                field1: MyFlags("ENG".to_string(), "ONG".to_string())
            }
        );
    }

    #[test]
    fn test_tuple_field() {
        let data = [
            0x82, 0x2d, 0x01, 0x00, 0x03, 0x00, 0x0f, 0x00, 0x03, 0x00, 0x45, 0x4e, 0x47, 0x0f,
            0x00, 0x03, 0x00, 0x4f, 0x4e, 0x47, 0x04, 0x00,
        ];

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyStruct {
            field1: (String, String),
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, "field1");

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                field1: ("ENG".to_string(), "ONG".to_string())
            }
        );
    }

    #[test]
    fn test_newtype_field() {
        let data = [
            0x82, 0x2d, 0x01, 0x00, 0x0f, 0x00, 0x03, 0x00, 0x45, 0x4e, 0x47,
        ];

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyStruct {
            field1: MyString,
        }

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct MyString(String);

        let mut map = HashMap::new();
        map.insert(0x2d82, "field1");

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                field1: MyString("ENG".to_string())
            }
        );
    }

    #[test]
    fn test_consecutive_nested_object() {
        let data = [
            0xc9, 0x2e, 0x01, 0x00, 0x03, 0x00, 0xe2, 0x28, 0x01, 0x00, 0x0c, 0x00, 0x01, 0x00,
            0x00, 0x00, 0x04, 0x00, 0xc9, 0x2e, 0x01, 0x00, 0x03, 0x00, 0xe2, 0x28, 0x01, 0x00,
            0x0c, 0x00, 0x02, 0x00, 0x00, 0x00, 0x04, 0x00, 0x82, 0x2d, 0x01, 0x00, 0x0f, 0x00,
            0x03, 0x00, 0x45, 0x4e, 0x47,
        ];

        #[derive(JominiDeserialize, PartialEq, Debug)]
        struct MyStruct {
            #[jomini(duplicated)]
            savegame_version: Vec<Version>,
            field1: String,
        }

        #[derive(Deserialize, PartialEq, Debug)]
        struct Version {
            first: i32,
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, "field1");
        map.insert(0x2ec9, "savegame_version");
        map.insert(0x28e2, "first");

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                savegame_version: vec![Version { first: 1 }, Version { first: 2 }],
                field1: String::from("ENG"),
            }
        );
    }

    #[test]
    fn test_consecutive_nested_nested_object() {
        let data = [
            0xc9, 0x2e, 0x01, 0x00, 0x03, 0x00, 0xe2, 0x28, 0x01, 0x00, 0x03, 0x00, 0x82, 0x2d,
            0x01, 0x00, 0x0c, 0x00, 0x02, 0x00, 0x00, 0x00, 0x04, 0x00, 0x04, 0x00, 0xc9, 0x2e,
            0x01, 0x00, 0x03, 0x00, 0xe2, 0x28, 0x01, 0x00, 0x03, 0x00, 0x82, 0x2d, 0x01, 0x00,
            0x0c, 0x00, 0x03, 0x00, 0x00, 0x00, 0x04, 0x00, 0x04, 0x00,
        ];

        #[derive(JominiDeserialize, PartialEq, Debug)]
        struct MyStruct {
            #[jomini(duplicated)]
            savegame_version: Vec<Version>,
        }

        #[derive(JominiDeserialize, PartialEq, Debug)]
        struct Version {
            #[jomini(duplicated)]
            field: Vec<MyField>,
        }

        #[derive(Deserialize, PartialEq, Debug)]
        struct MyField {
            first: i32,
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, "first");
        map.insert(0x2ec9, "savegame_version");
        map.insert(0x28e2, "field");

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                savegame_version: vec![
                    Version {
                        field: vec![MyField { first: 2 }]
                    },
                    Version {
                        field: vec![MyField { first: 3 }]
                    }
                ]
            }
        );
    }

    #[test]
    fn test_consecutive_empty_nested_nested_object() {
        let data = [
            0xc9, 0x2e, 0x01, 0x00, 0x03, 0x00, 0x04, 0x00, 0xc9, 0x2e, 0x01, 0x00, 0x03, 0x00,
            0xe2, 0x28, 0x01, 0x00, 0x03, 0x00, 0x82, 0x2d, 0x01, 0x00, 0x0c, 0x00, 0x03, 0x00,
            0x00, 0x00, 0x04, 0x00, 0x04, 0x00,
        ];

        #[derive(JominiDeserialize, PartialEq, Debug)]
        struct MyStruct {
            #[jomini(duplicated)]
            savegame_version: Vec<Version>,
        }

        #[derive(JominiDeserialize, PartialEq, Debug)]
        struct Version {
            #[jomini(duplicated)]
            field: Vec<MyField>,
        }

        #[derive(Deserialize, PartialEq, Debug)]
        struct MyField {
            first: i32,
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, "first");
        map.insert(0x2ec9, "savegame_version");
        map.insert(0x28e2, "field");

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                savegame_version: vec![
                    Version { field: vec![] },
                    Version {
                        field: vec![MyField { first: 3 }]
                    }
                ]
            }
        );
    }

    #[test]
    fn test_non_consecutive_fields() {
        let data = [
            0x82, 0x2d, 0x01, 0x00, 0x14, 0x00, 0x59, 0x00, 0x00, 0x00, 0x82, 0x2d, 0x01, 0x00,
            0x14, 0x00, 0x5a, 0x00, 0x00, 0x00, 0xe3, 0x28, 0x01, 0x00, 0x0c, 0x00, 0x0b, 0x00,
            0x00, 0x00, 0x82, 0x2d, 0x01, 0x00, 0x14, 0x00, 0x5b, 0x00, 0x00, 0x00,
        ];

        #[derive(JominiDeserialize, PartialEq, Eq, Debug)]
        struct MyStruct {
            #[jomini(duplicated)]
            field1: Vec<u32>,
            second: i32,
        }

        let mut map = HashMap::new();
        map.insert(0x2d82, "field1");
        map.insert(0x28e3, "second");

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                field1: vec![89, 90, 91],
                second: 11
            }
        );
    }

    #[test]
    fn test_meta() {
        let data = &include_bytes!("../../tests/fixtures/meta.bin")["EU4bin".len()..];

        #[derive(Deserialize, PartialEq, Eq, Debug)]
        struct Meta {
            campaign_id: String,
        }

        let mut map = HashMap::new();
        map.insert(0x337f, "campaign_id");

        let actual: Meta = from_owned(data, &map).unwrap();
        assert_eq!(
            actual,
            Meta {
                campaign_id: String::from("72ce90e3-eff3-4be4-9395-f1c3d33fd1c7"),
            }
        );
    }

    #[test]
    fn test_deserialize_rgb() {
        let data = [
            0x3a, 0x05, 0x01, 0x00, 0x43, 0x02, 0x03, 0x00, 0x14, 0x00, 0x6e, 0x00, 0x00, 0x00,
            0x14, 0x00, 0x1b, 0x00, 0x00, 0x00, 0x14, 0x00, 0x1b, 0x00, 0x00, 0x00, 0x04, 0x00,
        ];

        let mut map = HashMap::new();
        map.insert(0x053a, "color");

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                color: Color {
                    red: 110,
                    blue: 27,
                    green: 27
                }
            }
        );

        #[derive(Deserialize, Debug, PartialEq)]
        struct MyStruct {
            color: Color,
        }

        #[derive(Debug, PartialEq)]
        struct Color {
            red: u8,
            blue: u8,
            green: u8,
        }

        impl<'de> Deserialize<'de> for Color {
            fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
            where
                D: Deserializer<'de>,
            {
                let [red, green, blue]: [u8; 3] = Deserialize::deserialize(deserializer)?;
                Ok(Color { red, green, blue })
            }
        }
    }

    #[test]
    fn test_deserialize_rgba() {
        let data = [
            0x3a, 0x05, 0x01, 0x00, 0x43, 0x02, 0x03, 0x00, 0x14, 0x00, 0x6e, 0x00, 0x00, 0x00,
            0x14, 0x00, 0x1b, 0x00, 0x00, 0x00, 0x14, 0x00, 0x1b, 0x00, 0x00, 0x00, 0x14, 0x00,
            0x1c, 0x00, 0x00, 0x00, 0x04, 0x00,
        ];

        let mut map = HashMap::new();
        map.insert(0x053a, "color");

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                color: (110, 27, 27, 28)
            }
        );

        #[derive(Deserialize, Debug, PartialEq)]
        struct MyStruct {
            color: (u8, u8, u8, u8),
        }
    }

    #[test]
    fn test_deserialize_skip_rgb() {
        let data = [
            0x3a, 0x05, 0x01, 0x00, 0x43, 0x02, 0x03, 0x00, 0x14, 0x00, 0x6e, 0x00, 0x00, 0x00,
            0x14, 0x00, 0x1b, 0x00, 0x00, 0x00, 0x14, 0x00, 0x1b, 0x00, 0x00, 0x00, 0x04, 0x00,
        ];

        let mut map = HashMap::new();
        map.insert(0x053a, "color");

        let actual: MyStruct = from_owned(&data[..], &map).unwrap();
        assert_eq!(actual, MyStruct { something: None });

        #[derive(Deserialize, Debug, PartialEq)]
        struct MyStruct {
            something: Option<i32>,
        }
    }

    #[test]
    fn test_object_template_support() {
        // The pattern `{ key=value }=result` becomes an array: [object, value, object, value, ...]
        let mut resolver_map = std::collections::HashMap::new();
        resolver_map.insert(0x2000, "obj".to_string());
        resolver_map.insert(0x2001, "id".to_string());
        resolver_map.insert(0x2002, "type".to_string());
        resolver_map.insert(0x2003, "admin".to_string());
        resolver_map.insert(0x2004, "diplo".to_string());

        let token_map = resolver_map
            .iter()
            .map(|(k, v)| (v.clone(), *k))
            .collect::<std::collections::HashMap<_, _>>();

        let data = text_to_binary(
            b"obj={ { id=31 type=admin }=16 { id=32 type=diplo }=18 }",
            &token_map,
        )
        .unwrap();

        #[derive(Deserialize, PartialEq, Debug)]
        struct TemplateKey {
            id: i32,
            #[serde(rename = "type")]
            key_type: String,
        }

        #[derive(PartialEq, Debug)]
        struct ObjectTemplateList(Vec<(TemplateKey, i32)>);

        impl<'de> Deserialize<'de> for ObjectTemplateList {
            fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
            where
                D: serde::Deserializer<'de>,
            {
                use serde::de::{SeqAccess, Visitor};

                struct ObjectTemplateVisitor;

                impl<'de> Visitor<'de> for ObjectTemplateVisitor {
                    type Value = ObjectTemplateList;

                    fn expecting(&self, formatter: &mut std::fmt::Formatter) -> std::fmt::Result {
                        formatter.write_str("a sequence of alternating objects and values")
                    }

                    fn visit_seq<A>(self, mut seq: A) -> Result<Self::Value, A::Error>
                    where
                        A: SeqAccess<'de>,
                    {
                        let mut entries = Vec::new();

                        while let Some(key) = seq.next_element::<TemplateKey>()? {
                            if let Some(value) = seq.next_element::<i32>()? {
                                entries.push((key, value));
                            } else {
                                return Err(serde::de::Error::custom("Expected value after key"));
                            }
                        }

                        Ok(ObjectTemplateList(entries))
                    }
                }

                deserializer.deserialize_seq(ObjectTemplateVisitor)
            }
        }

        #[derive(Deserialize, PartialEq, Debug)]
        struct MyStruct {
            obj: ObjectTemplateList,
        }

        let actual: MyStruct = from_owned(&data[..], &resolver_map).unwrap();
        assert_eq!(
            actual,
            MyStruct {
                obj: ObjectTemplateList(vec![
                    (
                        TemplateKey {
                            id: 31,
                            key_type: "admin".to_string()
                        },
                        16
                    ),
                    (
                        TemplateKey {
                            id: 32,
                            key_type: "diplo".to_string()
                        },
                        18
                    ),
                ])
            }
        );
    }

    #[test]
    fn test_deserialize_bytes() {
        #[derive(PartialEq, Debug)]
        struct ByteField(Vec<u8>);

        impl<'de> Deserialize<'de> for ByteField {
            fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
            where
                D: serde::Deserializer<'de>,
            {
                struct ByteVisitor;

                impl<'de> Visitor<'de> for ByteVisitor {
                    type Value = ByteField;

                    fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
                        formatter.write_str("bytes")
                    }

                    fn visit_bytes<E>(self, v: &[u8]) -> Result<Self::Value, E>
                    where
                        E: de::Error,
                    {
                        Ok(ByteField(v.to_vec()))
                    }

                    fn visit_borrowed_bytes<E>(self, v: &[u8]) -> Result<Self::Value, E>
                    where
                        E: de::Error,
                    {
                        Ok(ByteField(v.to_vec()))
                    }

                    fn visit_byte_buf<E>(self, v: Vec<u8>) -> Result<Self::Value, E>
                    where
                        E: de::Error,
                    {
                        Ok(ByteField(v))
                    }
                }

                deserializer.deserialize_bytes(ByteVisitor)
            }
        }

        #[derive(JominiDeserialize, Debug, PartialEq)]
        struct MyStruct {
            #[jomini(token = 0x1234)]
            text_field: ByteField,
            #[jomini(token = 0x5678)]
            text_field2: String,
        }

        let out = Vec::new();
        let mut writer = std::io::Cursor::new(out);
        for token in [
            Token::Id(0x1234),
            Token::Equal,
            Token::Quoted(Scalar::new(br#"Joe \"Captain\" Rogers "#)),
            Token::Id(0x5678),
            Token::Equal,
            Token::Quoted(Scalar::new(br#"Joe \"Captain\" Rogers "#)),
        ] {
            token.write(&mut writer).unwrap();
        }

        let binary_data = writer.into_inner();
        let hash = HashMap::<u16, &str>::new();
        let actual: MyStruct = from_slice(&binary_data, &hash).unwrap();

        assert_eq!(
            actual,
            MyStruct {
                text_field: ByteField(b"Joe \\\"Captain\\\" Rogers ".to_vec()),
                text_field2: String::from("Joe \\\"Captain\\\" Rogers")
            }
        );
    }

    #[test]
    fn test_fixed5_u8_deserialization() {
        #[derive(Deserialize, Debug, PartialEq)]
        struct MyStruct {
            field1: f64,
        }

        // Binary format: field_id(0x2d82) + EQUAL(0x0001) + FIXED5_U8(0x0d48) + data(0x05)
        let data = [
            0x82, 0x2d, // field token ID (0x2d82)
            0x01, 0x00, // EQUAL lexeme (0x0001)
            0x48, 0x0d, // FIXED5_U8 lexeme (0x0d48)
            0x05, // raw value: 5
        ];

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));

        let actual: MyStruct = eu5_owned(&data, &map).unwrap();
        assert_eq!(actual.field1, 0.00005); // 5 / 100,000 = 0.00005
    }

    #[test]
    fn test_fixed5_u16_deserialization() {
        #[derive(Deserialize, Debug, PartialEq)]
        struct MyStruct {
            field1: f64,
        }

        // Binary format: field_id + EQUAL + FIXED5_U16(0x0d49) + data(0x04a0 = 1184)
        let data = [
            0x82, 0x2d, // field token ID
            0x01, 0x00, // EQUAL
            0x49, 0x0d, // FIXED5_U16 lexeme (0x0d49)
            0xa0, 0x04, // raw value: 1184 (little-endian)
        ];

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));

        let actual: MyStruct = eu5_owned(&data, &map).unwrap();
        assert_eq!(actual.field1, 0.01184); // 1184 / 100,000 = 0.01184
    }

    #[test]
    fn test_fixed5_u24_deserialization() {
        #[derive(Deserialize, Debug, PartialEq)]
        struct MyStruct {
            field1: f64,
            field2: f64,
        }

        // Binary format with two Fixed5_U24 values
        let data = [
            0x82, 0x2d, // field1 token ID
            0x01, 0x00, // EQUAL
            0x4a, 0x0d, // FIXED5_U24 lexeme (0x0d4a)
            0xbf, 0xd2, 0x14, // raw: 1364671 (little-endian)
            0x83, 0x2d, // field2 token ID
            0x01, 0x00, // EQUAL
            0x4a, 0x0d, // FIXED5_U24 lexeme (0x0d4a)
            0xa0, 0x25, 0x26, // raw: 2500000 (little-endian)
        ];

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));
        map.insert(0x2d83, String::from("field2"));

        let actual: MyStruct = eu5_owned(&data, &map).unwrap();
        assert_eq!(actual.field1, 13.64671); // 1364671 / 100,000
        assert_eq!(actual.field2, 25.0); // 2500000 / 100,000
    }

    #[test]
    fn test_fixed5_u32_deserialization() {
        #[derive(Deserialize, Debug, PartialEq)]
        struct MyStruct {
            field1: f64,
        }

        // Binary format: FIXED5_U32(0x0d4b) + data(0x00052d00 = 339200)
        let data = [
            0x82, 0x2d, // field token ID
            0x01, 0x00, // EQUAL
            0x4b, 0x0d, // FIXED5_U32 lexeme (0x0d4b)
            0x00, 0x2d, 0x05, 0x00, // raw: 339200 (little-endian)
        ];

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));

        let actual: MyStruct = eu5_owned(&data, &map).unwrap();
        assert_eq!(actual.field1, 3.392); // 339200 / 100,000 = 3.392
    }

    #[test]
    fn test_fixed5_u40_deserialization() {
        #[derive(Deserialize, Debug, PartialEq)]
        struct MyStruct {
            field1: f64,
        }

        // Binary format: FIXED5_U40(0x0d4c) + data(0x01101a1fd4 = 4565114836)
        let data = [
            0x82, 0x2d, // field token ID
            0x01, 0x00, // EQUAL
            0x4c, 0x0d, // FIXED5_U40 lexeme (0x0d4c)
            0xd4, 0x1f, 0x1a, 0x10, 0x01, // raw: 4565114836 (little-endian)
        ];

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));

        let actual: MyStruct = eu5_owned(&data, &map).unwrap();
        assert_eq!(actual.field1, 45651.14836); // 4565114836 / 100,000
    }

    #[test]
    fn test_fixed5_i8_deserialization() {
        #[derive(Deserialize, Debug, PartialEq)]
        struct MyStruct {
            field1: f64,
        }

        // Binary format: FIXED5_I8(0x0d4f) + data(0x7d = 125)
        let data = [
            0x82, 0x2d, // field token ID
            0x01, 0x00, // EQUAL
            0x4f, 0x0d, // FIXED5_I8 lexeme (0x0d4f)
            0x7d, // raw: 125 (will be negated)
        ];

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));

        let actual: MyStruct = eu5_owned(&data, &map).unwrap();
        assert_eq!(actual.field1, -0.00125); // -(125 / 100,000) = -0.00125
    }

    #[test]
    fn test_fixed5_i16_deserialization() {
        #[derive(Deserialize, Debug, PartialEq)]
        struct MyStruct {
            field1: f64,
        }

        // Binary format: FIXED5_I16(0x0d50) + data(0x02ee = 750)
        let data = [
            0x82, 0x2d, // field token ID
            0x01, 0x00, // EQUAL
            0x50, 0x0d, // FIXED5_I16 lexeme (0x0d50)
            0xee, 0x02, // raw: 750 (little-endian, will be negated)
        ];

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));

        let actual: MyStruct = eu5_owned(&data, &map).unwrap();
        assert_eq!(actual.field1, -0.0075); // -(750 / 100,000) = -0.0075
    }

    #[test]
    fn test_fixed5_i24_deserialization() {
        #[derive(Deserialize, Debug, PartialEq)]
        struct MyStruct {
            field1: f64,
        }

        // Binary format: FIXED5_I24(0x0d51) + data(0x4c4b40 = 5000000)
        let data = [
            0x82, 0x2d, // field token ID
            0x01, 0x00, // EQUAL
            0x51, 0x0d, // FIXED5_I24 lexeme (0x0d51)
            0x40, 0x4b, 0x4c, // raw: 5000000 (little-endian, will be negated)
        ];

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));

        let actual: MyStruct = eu5_owned(&data, &map).unwrap();
        assert_eq!(actual.field1, -50.0); // -(5000000 / 100,000) = -50.0
    }

    #[test]
    fn test_fixed5_i32_deserialization() {
        #[derive(Deserialize, Debug, PartialEq)]
        struct MyStruct {
            field1: f64,
        }

        // Binary format: FIXED5_I32(0x0d52) + data(0x05f45a60 = 99900000)
        let data = [
            0x82, 0x2d, // field token ID
            0x01, 0x00, // EQUAL
            0x52, 0x0d, // FIXED5_I32 lexeme (0x0d52)
            0x60, 0x5a, 0xf4, 0x05, // raw: 99900000 (little-endian, will be negated)
        ];

        let mut map = HashMap::new();
        map.insert(0x2d82, String::from("field1"));

        let actual: MyStruct = eu5_owned(&data, &map).unwrap();
        assert_eq!(actual.field1, -999.0); // -(99900000 / 100,000) = -999.0
    }

    /// Utility function for unit tests: converts text format to binary format
    fn text_to_binary(
        text: &[u8],
        token_map: &std::collections::HashMap<String, u16>,
    ) -> Result<Vec<u8>, Box<dyn std::error::Error>> {
        use crate::binary::Token as BinaryToken;
        use crate::text::Token as TextToken;
        use crate::text::TokenReader as TextTokenReader;
        use std::convert::TryFrom;
        use std::io::Write;

        let mut result = Vec::new();
        let mut reader = TextTokenReader::new(text);

        while let Ok(Some(token)) = reader.next() {
            match token {
                TextToken::Open => {
                    BinaryToken::Open.write(&mut result)?;
                }
                TextToken::Close => {
                    BinaryToken::Close.write(&mut result)?;
                }
                TextToken::Operator(_) => {
                    BinaryToken::Equal.write(&mut result)?;
                }
                TextToken::Quoted(scalar) => {
                    BinaryToken::Quoted(scalar).write(&mut result)?;
                }
                TextToken::Unquoted(scalar) => {
                    // Try to parse as boolean first (using Scalar method)
                    if let Ok(bool_val) = scalar.to_bool() {
                        BinaryToken::Bool(bool_val).write(&mut result)?;
                    }
                    // Try to parse as signed integer (using Scalar method)
                    else if let Ok(i64_val) = scalar.to_i64() {
                        if let Ok(i32_val) = i32::try_from(i64_val) {
                            BinaryToken::I32(i32_val).write(&mut result)?;
                        } else {
                            BinaryToken::I64(i64_val).write(&mut result)?;
                        }
                    } else if let Ok(u64_val) = scalar.to_u64() {
                        if let Ok(u32_val) = u32::try_from(u64_val) {
                            BinaryToken::U32(u32_val).write(&mut result)?;
                        } else {
                            BinaryToken::U64(u64_val).write(&mut result)?;
                        }
                    } else {
                        let text = std::str::from_utf8(scalar.as_bytes())?;

                        if let Some(&token_id) = token_map.get(text) {
                            result.write_all(&token_id.to_le_bytes())?;
                        } else {
                            BinaryToken::Unquoted(scalar).write(&mut result)?;
                        }
                    }
                }
            }
        }

        Ok(result)
    }

    /// Gives `data`, then fails with an error of `kind` and `msg` on every
    /// read after it.
    struct FailsAfter {
        data: &'static [u8],
        kind: std::io::ErrorKind,
        msg: &'static str,
    }

    impl FailsAfter {
        fn new(data: &'static [u8], msg: &'static str) -> Self {
            let kind = std::io::ErrorKind::Other;
            FailsAfter { data, kind, msg }
        }
    }

    impl std::io::Read for FailsAfter {
        fn read(&mut self, buf: &mut [u8]) -> std::io::Result<usize> {
            if self.data.is_empty() {
                return Err(std::io::Error::new(self.kind, self.msg));
            }
            let n = buf.len().min(self.data.len());
            buf[..n].copy_from_slice(&self.data[..n]);
            self.data = &self.data[n..];
            Ok(n)
        }
    }

    #[derive(Deserialize, Debug)]
    #[allow(dead_code)]
    struct TwoFields {
        field1: u32,
        field2: u32,
    }

    /// `field1=1`, and the data stops before `field2`.
    const ONE_FIELD: &[u8] = &[0x82, 0x2d, 0x01, 0x00, 0x14, 0x00, 0x01, 0x00, 0x00, 0x00];

    fn deserialize_two_fields(reader: impl std::io::Read, buffer_len: usize) -> Error {
        let map = HashMap::from([
            (0x2d82, String::from("field1")),
            (0x2d83, String::from("field2")),
        ]);
        let mut builder = eu4_builder();
        builder.reader_buffer(vec![0; buffer_len]);
        builder
            .deserialize_reader::<_, TwoFields, _>(reader, &map)
            .unwrap_err()
    }

    fn assert_reader_error(err: Error, kind: std::io::ErrorKind, msg: &str, offset: usize) {
        match err.kind() {
            crate::ErrorKind::Io(e) => assert_eq!(e.kind(), kind),
            kind => panic!("expected an io error, got {kind:?}"),
        }
        assert_eq!(
            err.to_string(),
            format!("io error: {msg} (offset: {offset})")
        );
    }

    #[test]
    fn reader_error_keeps_its_message_after_enough_bytes() {
        // The first read gives enough bytes for `field1`, so the error of the
        // next read is held until `field2` needs more bytes.
        let reader = FailsAfter::new(ONE_FIELD, "the blob changed");
        let err = deserialize_two_fields(reader, 1024);
        let other = std::io::ErrorKind::Other;
        assert_reader_error(err, other, "the blob changed", ONE_FIELD.len());
    }

    #[test]
    fn reader_error_keeps_its_message_when_the_first_read_fails() {
        let reader = FailsAfter::new(&[], "no permission");
        let err = deserialize_two_fields(reader, 1024);
        assert_reader_error(err, std::io::ErrorKind::Other, "no permission", 0);
    }

    #[test]
    fn reader_error_keeps_its_message_when_the_buffer_refills() {
        // A 4-byte buffer refills several times, so the stored position must
        // count the earlier windows.
        let reader = FailsAfter::new(ONE_FIELD, "inflate failed");
        let err = deserialize_two_fields(reader, 4);
        let other = std::io::ErrorKind::Other;
        assert_reader_error(err, other, "inflate failed", ONE_FIELD.len());
    }

    #[test]
    fn reader_error_of_an_early_end_keeps_its_message() {
        let eof = std::io::ErrorKind::UnexpectedEof;
        let reader = FailsAfter {
            data: ONE_FIELD,
            kind: eof,
            msg: "corrupt deflate stream",
        };
        let err = deserialize_two_fields(reader, 1024);
        assert_reader_error(err, eof, "corrupt deflate stream", ONE_FIELD.len());
    }

    #[test]
    fn data_that_ends_early_is_still_eof() {
        // The data ends in the middle of the value of `field1`.
        let data = &ONE_FIELD[..ONE_FIELD.len() - 1];
        let err = deserialize_two_fields(data, 1024);
        assert!(matches!(err.kind(), crate::ErrorKind::Eof), "{err:?}");
    }

    #[test]
    fn reader_error_keeps_its_message_through_a_direct_deserialize() {
        // Arena deserialization calls `T::deserialize` directly, skipping
        // `deserialize()`.
        let reader = FailsAfter::new(ONE_FIELD, "the blob changed");
        let map = HashMap::from([
            (0x2d82, String::from("field1")),
            (0x2d83, String::from("field2")),
        ]);
        let mut de = eu4_builder().from_reader(reader, &map);
        let err = TwoFields::deserialize(&mut de).unwrap_err();
        let other = std::io::ErrorKind::Other;
        assert_reader_error(err, other, "the blob changed", ONE_FIELD.len());
    }

    /// A field that is a default when its value is not a number.
    fn lossy<'de, D: Deserializer<'de>>(deserializer: D) -> Result<i32, D::Error> {
        Ok(i32::deserialize(deserializer).unwrap_or(-1))
    }

    #[derive(Debug, Default, Deserialize, PartialEq)]
    #[serde(default)]
    struct Misread {
        num: i32,
        #[serde(deserialize_with = "lossy")]
        lossy: i32,
        list: Vec<Lossy>,
        obj: Option<Box<Misread>>,
    }

    #[derive(Debug, Deserialize, PartialEq)]
    struct Lossy(#[serde(deserialize_with = "lossy")] i32);

    /// Reads `text` as the binary of it, from a slice and from a reader.
    fn misread(text: &str) -> Result<Misread, String> {
        let tokens = ["num", "lossy", "list", "obj", "unknown"];
        let resolver: HashMap<u16, &str> = (0x5000..).zip(tokens).collect();
        let mut data = Vec::new();
        for token in text.split_whitespace() {
            let id = match token {
                "=" => LexemeId::EQUAL,
                "{" => LexemeId::OPEN,
                "}" => LexemeId::CLOSE,
                num if num.parse::<i32>().is_ok() => LexemeId::I32,
                name => {
                    LexemeId::new(0x5000 + tokens.iter().position(|x| *x == name).unwrap() as u16)
                }
            };
            data.extend(id.0.to_le_bytes());
            data.extend(token.parse::<i32>().into_iter().flat_map(i32::to_le_bytes));
        }

        let slice = eu4_builder().deserialize_slice(&data, &resolver);
        let reader = eu4_builder().deserialize_reader(data.as_slice(), &resolver);
        let [slice, reader] = [slice, reader].map(|x| x.map_err(|e: Error| e.to_string()));
        assert_eq!(slice, reader, "{text}");
        reader
    }

    #[rstest]
    #[case::empty("lossy = { } num = 4")]
    #[case::list("lossy = { 1 2 } num = 4")]
    #[case::object("lossy = { num = 1 obj = { num = 2 } } num = 4")]
    #[case::blocks("lossy = { { 1 } { } } num = 4")]
    fn rejected_container_is_skipped(#[case] text: &str) {
        let expected = Misread {
            num: 4,
            lossy: -1,
            ..Misread::default()
        };
        assert_eq!(misread(text).unwrap(), expected);

        // In an object
        let actual = misread(&format!("obj = {{ {text} }} num = 5")).unwrap();
        assert_eq!(actual.obj.as_deref(), Some(&expected));
        assert_eq!(actual.num, 5);
    }

    #[test]
    fn rejected_element_is_skipped() {
        let actual = misread("list = { 1 { } { 2 { 3 } } 4 } num = 5").unwrap();
        assert_eq!(actual.list, [1, -1, -1, 4].map(Lossy));
        assert_eq!(actual.num, 5);
    }

    #[rstest]
    #[case("{ }")]
    #[case("{ 1 }")]
    #[case("{ 1 2 }")]
    #[case("{ { } }")]
    #[case("{ num = 1 }")]
    #[case("{ num = { 1 } } { 2 }")]
    fn ghost_object_is_skipped(#[case] ghost: &str) {
        let actual = misread(&format!("{ghost} obj = {{ {ghost} num = 3 }} num = 4")).unwrap();
        assert_eq!(actual.obj.unwrap().num, 3);
        assert_eq!(actual.num, 4);
    }

    /// The value that is skipped for the key is the close of its object, so
    /// the object isn't closed.
    #[rstest]
    #[case("obj = { unknown } num = 4")]
    #[case("obj = { num = 3 unknown } num = 4")]
    fn key_without_value_is_an_error(#[case] text: &str) {
        misread(text).unwrap_err();
    }

    #[rstest]
    #[case("}", 0)]
    #[case("num = 4 }", 10)]
    #[case("num = 4 } lossy = 5", 10)]
    fn close_at_the_root_is_an_error(#[case] text: &str, #[case] offset: usize) {
        let expected =
            format!("invalid syntax encountered: unexpected close at the root (offset: {offset})");
        assert_eq!(misread(text).unwrap_err(), expected);
    }

    /// A save that is cut within an id is not a whole save.
    #[test]
    fn test_lone_last_byte() {
        let data = [
            0x00, 0x20, 0x01, 0x00, 0x0c, 0x00, 0x05, 0x00, 0x00, 0x00, 0x99,
        ];
        let resolver = HashMap::from([(0x2000u16, "a")]);
        type Fields = HashMap<String, i32>;

        let expected = Fields::from([("a".to_string(), 5)]);
        let whole = &data[..data.len() - 1];
        assert_eq!(from_owned::<_, Fields>(whole, &resolver).unwrap(), expected);

        from_slice::<_, Fields>(&data, &resolver).unwrap_err();
        eu4_builder()
            .deserialize_reader::<_, Fields, _>(&data[..], &resolver)
            .unwrap_err();
    }
}

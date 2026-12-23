use crate::models::BStr;
use arena_serde::ArenaDeserialize;
use serde::{Deserializer, de};
use std::{fmt, marker::PhantomData};

/// A value that the save has as a bare string when it needs only that, and
/// otherwise as a block.
#[derive(Debug)]
pub enum StringOr<'bump, Block> {
    String(BStr<'bump>),
    Block(Block),
}

impl<'bump, Block> ArenaDeserialize<'bump> for StringOr<'bump, Block>
where
    Block: ArenaDeserialize<'bump>,
{
    fn deserialize_in_arena<'de, D>(
        deserializer: D,
        allocator: &'bump arena_serde::Arena,
    ) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        struct StringOrVisitor<'bump, Block> {
            allocator: &'bump arena_serde::Arena,
            marker: PhantomData<Block>,
        }

        impl<'de, 'bump, Block> de::Visitor<'de> for StringOrVisitor<'bump, Block>
        where
            Block: ArenaDeserialize<'bump>,
        {
            type Value = StringOr<'bump, Block>;

            fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
                formatter.write_str("a string or a block")
            }

            fn visit_str<E>(self, v: &str) -> Result<Self::Value, E> {
                let value = self.allocator.alloc_slice_copy(v.as_bytes());
                Ok(StringOr::String(BStr::new(value)))
            }

            fn visit_map<A>(self, map: A) -> Result<Self::Value, A::Error>
            where
                A: de::MapAccess<'de>,
            {
                let deserializer = de::value::MapAccessDeserializer::new(map);
                Block::deserialize_in_arena(deserializer, self.allocator).map(StringOr::Block)
            }
        }

        // Binary saves give a block to `visit_map` only when asked for a map.
        deserializer.deserialize_map(StringOrVisitor {
            allocator,
            marker: PhantomData,
        })
    }
}

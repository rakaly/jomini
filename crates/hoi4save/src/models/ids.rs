use serde::Serialize;
use std::num::NonZeroU32;

macro_rules! id {
    ($(#[$meta:meta])* $name:ident) => {
        $(#[$meta])*
        #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, Serialize)]
        #[serde(transparent)]
        pub struct $name(NonZeroU32);

        impl $name {
            /// `None` for 0
            pub fn new(id: u32) -> Option<Self> {
                NonZeroU32::new(id).map(Self)
            }

            pub fn value(self) -> u32 {
                self.0.get()
            }
        }

        impl From<NonZeroU32> for $name {
            fn from(id: NonZeroU32) -> Self {
                Self(id)
            }
        }
    };
}

id!(
    /// The number of a state in the game files, from 1
    StateId
);

id!(
    /// The number of a province in the game files, from 1. It can be land, sea
    /// or a lake.
    ProvinceId
);

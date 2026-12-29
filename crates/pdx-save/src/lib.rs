//! Parsers for the parts of the save format that several Paradox games share,
//! such as databases of numbered entries. The models of one game, and what only
//! that game needs, belong in the crate of that game.
#![forbid(unsafe_code)]

mod color;
mod maybe;
mod pairs;
mod slot;

pub use color::Color;
pub use maybe::Maybe;
pub use pairs::*;
pub use slot::SlotDatabase;

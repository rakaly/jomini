//! The parts that the saves of several Paradox games have in common.
//!
//! What is here is about the format of a save, and the models of at least two
//! games use it. The countries, wars and so on of a game are in its own crate.
#![forbid(unsafe_code)]

mod maybe;
mod pairs;
mod slot;

pub use maybe::Maybe;
pub use pairs::*;
pub use slot::SlotDatabase;

//! The Foundry core without Echidna: a loop around the core and one machine, for tests, measurements
//! and comparisons with forge. The program is in examples/foundry_fuzz.rs.
pub mod files;
mod session;
#[cfg(test)]
mod tests;
pub use session::{Session, Step};

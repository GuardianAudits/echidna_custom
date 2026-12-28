//! The part of Foundry that decides the next call, as a module of its own.
//!
//! `api` is the interface. `setup` turns the start data into Foundry's objects, `run` is the loop
//! over the calls. Everything that makes or changes calls is Foundry's own code in the package
//! `foundry-evm-fuzz`. Nothing here knows a machine: the crate `foundry_driver` puts both together.
pub mod api;
mod call;
mod compared;
mod corpus;
mod frontier;
mod learn;
mod run;
mod settings;
mod setup;
#[allow(dead_code, reason = "one field serves Foundry's symbolic solver, which is not here")]
mod snapshot;
mod solve;
mod state;
#[cfg(test)]
mod tests;
pub use api::*;

//! Riddle tool driver for `riddle fmt`, `riddle run`, and `riddle repl`.
//!
//! The REPL recompiles accepted source for static checks and resumes its
//! interpreter frame for each new statement. Bindings initialize immediately
//! and retain their values until reset or session end. Runtime traps clear
//! bindings and preserve definitions.

pub mod repl;

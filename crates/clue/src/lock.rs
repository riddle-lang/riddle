//! This file is about the Clue.lock file

use crate::CLUE_LOCK;
use serde::Deserialize;
use std::fs::read;
use std::path::PathBuf;

#[derive(Debug, Deserialize)]
pub struct ClueLock {
    packages: Vec<Package>,
}

#[derive(Debug, Deserialize)]
pub struct Package {
    name: String,
    version: String,
    source: Option<String>,
    checksum: Option<String>,
    dependencies: Option<Vec<String>>,
}

pub fn parse_lock_file(crate_path: PathBuf) -> anyhow::Result<ClueLock> {
    let source = read(crate_path.join(CLUE_LOCK))?;
    let src = String::from_utf8(source)?;
    let toml: ClueLock = toml::from_str(src.as_str())?;

    todo!()
}
use crate::CLUE_TOML;
use anyhow::anyhow;
use semver::{Version, VersionReq};
use serde::Deserialize;
use std::collections::{BTreeMap, HashMap};
use std::env;
use std::fs::read;
use std::path::PathBuf;

const WEB_CRATE_CACHE_PATH: &str = ".clue/registry/cache";
const WEB_CRATE_SRC_PATH: &str = ".clue/registry/src";

#[derive(Debug, Deserialize)]
pub struct ClueConfig {
    package: Option<CAPackage>,
    dependencies: CADependencies,
}

// CA is Config Args
#[derive(Debug, Deserialize)]
pub struct CAPackage {
    name: Option<String>,
    version: Option<Version>,
}

#[derive(Debug, Deserialize)]
pub struct CADependencies(BTreeMap<String, CADependency>);

#[derive(Debug, Deserialize)]
#[serde(untagged)]
pub enum CADependency {
    /// math = "0.1.0"
    Version(VersionReq),
    /// math = { version = "0.1.0" } 或 math.workspace = true
    Detail(CADependencyDetail),
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct CADependencyDetail {
    // 显式声明未知字段为错误
    #[serde(default)]
    workspace: bool,
    version: Option<VersionReq>,
    path: Option<String>,
}

pub fn build() -> anyhow::Result<()> {
    // 查找 Clue.toml

    Ok(())
}

pub fn get_all_clue_toml() -> anyhow::Result<()>{
    let path = env::current_dir()?;
    let toml_map: HashMap<PathBuf, ClueConfig> = HashMap::new();

    let now_config = get_config_path(path)?;
    


    return Ok(());

    fn get_config_path(mut path: PathBuf) -> anyhow::Result<PathBuf> {
        while !path.join(CLUE_TOML).exists() {
            if path.is_empty(){
                return Err(anyhow!("Not Found Clue.toml"));
            }
            path.pop();
        }
        Ok(path)
    }

    fn cast(path: PathBuf) -> anyhow::Result<ClueConfig>{
        let src = String::from_utf8(read(path)?)?;
        let config = toml::from_str::<ClueConfig>(&src)?;
        Ok(config)
    }
}

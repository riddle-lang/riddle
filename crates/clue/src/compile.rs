use std::env;
use crate::CLUE_TOML;
use anyhow::anyhow;
use glob::glob;
use std::fs::read;
use std::path::PathBuf;
use toml::Table;

pub fn analyze_project() -> anyhow::Result<()> {
    let package_file = String::from_utf8(read(CLUE_TOML)?)?;
    let package_toml: Table = toml::from_str(&package_file)?;

    let crates = get_crates_path(&package_toml)?;

    println!("{:#?}", crates);

    Ok(())
}

fn get_crates_path(config: &Table) -> anyhow::Result<Vec<PathBuf>> {
    if let Some(crates) = config.get("crates") {
        if let Some(members) = crates.get("members") {
            let members = members.as_array().ok_or_else(|| anyhow!("Crates members must be array"))?;
            let mut paths = vec![];
            for i in members{
                let p = i.as_str().ok_or_else(|| anyhow!("Crates members must be string"))?;
                paths.push(p.to_string());
            }
            return Ok(expand_crate_paths(paths.as_slice()));
        }
    }else{
        let root_dir = env::current_dir()?;
        if root_dir.join("src").exists(){
            return Ok(vec![root_dir]);
        }
    }

    Err(anyhow!("No crates found"))
}

fn expand_crate_paths(patterns: &[String]) -> Vec<PathBuf> {
    let mut result = Vec::new();

    for pat in patterns {
        let paths = match glob(pat) {
            Ok(paths) => paths,
            Err(e) => {
                eprintln!("skip invalid glob pattern {pat:?}: {e}");
                continue;
            }
        };

        for entry in paths {
            match entry {
                Ok(p) if p.is_dir() && p.join(CLUE_TOML).exists() => result.push(p),
                Ok(_) => {}
                Err(e) => eprintln!("glob error in pattern {pat:?}: {e}"),
            }
        }
    }

    result.sort();
    result.dedup();
    result
}

pub fn compile_crate() -> anyhow::Result<()> {
    analyze_project()?;
    Ok(())
}

pub mod compile;
pub mod diagnosis;

use crate::compile::{BuildOption, compile};
use clap::Parser;
use std::path::PathBuf;
use utils::CrateType::Bin;

#[derive(Parser)]
#[command(name = "riddlec", about = "Riddle complier")]
struct Args {
    #[arg(required = true)]
    inputs: Vec<PathBuf>,
}

fn main() -> anyhow::Result<()> {
    let args = Args::parse();

    compile(BuildOption {
        crate_name: "main".parse()?,
        crate_type: Bin,
        input: args.inputs,
    })?;

    Ok(())
}

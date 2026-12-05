pub mod compile;

use crate::compile::{BuildOption, compile};
use clap::Parser;
use std::path::PathBuf;
use std::process::exit;
use utils::CrateType::Bin;

#[derive(Parser)]
#[command(name = "riddlec", about = "Riddle complier")]
struct Args {
    #[arg(required = true)]
    inputs: Vec<PathBuf>,
}

fn run() -> anyhow::Result<()> {
    let args = Args::parse();

    compile(BuildOption {
        crate_name: "main".parse()?,
        crate_type: Bin,
        input: args.inputs,
    })?;

    Ok(())
}

fn main() {
    if let Err(e) = run() {
        eprintln!("Error: {e}");
        exit(42);
    }
}

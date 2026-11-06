pub mod compile;
pub mod diagnosis;

use crate::compile::{BuildOption, compile};
use crate::diagnosis::{DiagnosisKind, print_text_error};
use clap::Parser;
use std::path::PathBuf;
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
    let r = run();
    if r.is_err() {
        print_text_error(r.err().unwrap().to_string().as_str(), DiagnosisKind::Error);
    }
}

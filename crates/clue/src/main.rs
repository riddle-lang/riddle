pub mod project;

use clap::{Parser, Subcommand};
use crate::project::build;

const CLUE_TOML: &str = "Clue.toml";
const CLUE_LOCK: &str = "Clue.lock";

#[derive(Parser)]
#[command(name = "clue", about = "Riddle's package manager")]
struct Cli {
    #[command(subcommand)]
    command: Commands
}

#[derive(Subcommand)]
enum Commands {
    Run,
    Build,
}


fn main() {
    let cli = Cli::parse();

    match &cli.command{
        Commands::Run => {
            todo!()
        }
        Commands::Build =>{
            build().unwrap();
        }
    }
}

pub mod compile;
pub mod increment;
pub mod lock;

use clap::{Parser, Subcommand};
use crate::compile::compile_crate;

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
            let r = compile_crate();
            if r.is_err(){
                println!("{}", r.err().unwrap());
            }
        }
    }
}

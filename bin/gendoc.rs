use nom::Parser;
use nom::character::complete::space0;
use nom::combinator::all_consuming;
use nom::sequence::delimited;
use stlcpp::errors::Error;
use stlcpp::module::{Import, ModuleTree};
use stlcpp::parse::Span;
use stlcpp::term::Term;
use stlcpp::term::parse::parse_term;
use stlcpp::term::tokens::{Desugared, SpannedToken};
use stlcpp::r#type::named_type::NamedType;

use std::fmt::Write as _;
use std::fs::File;
use std::io::{self, Write as _};
use std::path::{Path, PathBuf};
use std::process::exit;

use clap::Parser as ClapParser;

#[derive(ClapParser, Debug)]
#[command(
    name = "stlcpp",
    about = "STLC++, a functional language for teaching PL design"
)]
struct Cli {
    /// Path the the top-level module to generate documentation from
    /// ```
    /// nix-shell -p python3 --run "python3 -m http.server 8000 -d $(nix-build -A docs)"
    /// ```
    file: String,
}

fn write_docs_rec(mt: ModuleTree) -> Result<(), Box<dyn std::error::Error>> {
    let ModuleTree(m, mts) = mt;
    let name = m.name.to_string_lossy();
    if name.len() > 0 { // FIXME WHAT

    let mut docs = String::new();
    for (doc, d) in m.declarations {
        let name = &d.name;
        let span = &d.ty.position;
            let beginning_of_line = span.extra[..span.location_offset()]
        .rfind('\n')
        .unwrap_or(0);
    let end_of_line = span.extra[span.location_offset()..]
        .find('\n')
        .map(|i| i + span.location_offset())
        .unwrap_or(span.extra.len());
    let ty = &span.extra[beginning_of_line..end_of_line]; // TODO can the type span multiple lines?

        writeln!(&mut docs, "## `{name}`")?;
        writeln!(&mut docs, "\n```stlcpp{ty}\n```\n")?;
        if let Some(doc) = doc {
            writeln!(&mut docs, "{doc}")?;
        }
    }
    std::fs::write(format!("src/{name}.md"), docs)?;
    let mut file = File::options().append(true).open("src/SUMMARY.md")?;
    writeln!(&mut file, "- [{name}](./{name}.md)")?;
    }

    for mt in mts {
        write_docs_rec(mt)?;
    }
    Ok(())
}

fn main_res() -> Result<(), Box<dyn std::error::Error>> {
    let cli = Cli::parse();

    // Helper: load module if a file is provided, otherwise just use prelude context.
    let i = Import(PathBuf::from(cli.file));
    let mt = i.resolve(PathBuf::default(), &Default::default())?;
    mt.type_check()?;

    std::fs::write("src/SUMMARY.md", format!("# Summary\n\n"))?;
    write_docs_rec(mt)?;

    Ok(())
}

fn main() {
    match main_res() {
        Err(err) => {
            eprintln!("{err}");
            exit(1);
        }
        Ok(()) => exit(0),
    }
}

use std::{path::PathBuf, time::Duration};

use anyhow::{Context, bail};
use moonshot::toolchain::{Toolchain, WorkDir};

const USAGE: &str = "\
Usage:
  moonshot <file.moon>                  Compile to yaYUL assembly on stdout
  moonshot build <file.moon> [-o FILE]  Compile to yaYUL assembly (stdout unless -o)
  moonshot run <file.moon> [OPTIONS]    Compile, assemble with yaYUL and run on yaAGC until EXIT

Options for run:
  --print SYMBOL     Print an erasable symbol's value at EXIT (repeatable; default ASSRTVAL)
  --timeout SECONDS  Give up if EXIT isn't reached in time (default 10)
  --keep             Keep the assembly, listing and rope, and print where they are

run finds yaYUL and yaAGC through MOONSHOT_YAYUL/MOONSHOT_YAAGC, MOONSHOT_AGC_TOOLS, the
repository's .agc-tools/bin (scripts/install-agc-tools.sh) or PATH.";

fn main() {
    if let Err(e) = try_main(std::env::args().skip(1).collect()) {
        eprintln!("Error: {e:#}");
        std::process::exit(1);
    }
}

fn try_main(args: Vec<String>) -> anyhow::Result<()> {
    match args.first().map(String::as_str) {
        None | Some("-h" | "--help" | "help") => {
            println!("{USAGE}");
            Ok(())
        }
        Some("build") => build(&args[1..]),
        Some("run") => run(&args[1..]),
        Some(file) if !file.starts_with('-') && args.len() == 1 => {
            print!("{}", moonshot::compile_file(&PathBuf::from(file))?);
            Ok(())
        }
        Some(_) => bail!("unrecognised arguments: {}\n\n{USAGE}", args.join(" ")),
    }
}

fn build(args: &[String]) -> anyhow::Result<()> {
    let mut input = None;
    let mut output = None;
    let mut args = args.iter();
    while let Some(arg) = args.next() {
        match arg.as_str() {
            "-o" | "--output" => output = Some(PathBuf::from(args.next().context("-o needs a file name")?)),
            other if input.is_none() && !other.starts_with('-') => input = Some(PathBuf::from(other)),
            other => bail!("unexpected argument `{other}`\n\n{USAGE}"),
        }
    }

    let input = input.context("build needs a source file")?;
    let assembly = moonshot::compile_file(&input)?;
    match output {
        Some(path) => std::fs::write(&path, assembly).with_context(|| format!("writing {}", path.display())),
        None => {
            print!("{assembly}");
            Ok(())
        }
    }
}

fn run(args: &[String]) -> anyhow::Result<()> {
    let mut input = None;
    let mut symbols = Vec::new();
    let mut timeout = Duration::from_secs(10);
    let mut keep = false;
    let mut args = args.iter();
    while let Some(arg) = args.next() {
        match arg.as_str() {
            "--print" => symbols.push(args.next().context("--print needs a symbol")?.clone()),
            "--timeout" => {
                let seconds: f64 = args
                    .next()
                    .context("--timeout needs a number")?
                    .parse()
                    .context("--timeout")?;
                timeout = Duration::from_secs_f64(seconds);
            }
            "--keep" => keep = true,
            other if input.is_none() && !other.starts_with('-') => input = Some(PathBuf::from(other)),
            other => bail!("unexpected argument `{other}`\n\n{USAGE}"),
        }
    }

    let input = input.context("run needs a source file")?;
    if symbols.is_empty() {
        symbols.push("ASSRTVAL".to_string());
    }

    let assembly = moonshot::compile_file(&input)?;
    let toolchain = Toolchain::locate()?;
    let name = input.file_stem().and_then(|s| s.to_str()).unwrap_or("program");
    let mut dir = WorkDir::new(name)?;

    let result = (|| {
        let rope = toolchain.assemble(&assembly, &dir, name)?;
        let symbols: Vec<&str> = symbols.iter().map(String::as_str).collect();
        toolchain.run_to_exit(&rope, &symbols, timeout)
    })();

    if keep || result.is_err() {
        eprintln!("Files kept in {}", dir.keep().display());
    }

    for (symbol, value) in result?.values {
        println!("{symbol} = {value}");
    }

    Ok(())
}

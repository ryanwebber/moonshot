use std::path::PathBuf;

use anyhow::{Context, bail};
use harness::{Oracle, Script, Toolchain, WorkDir, YaAgc};
use moonshot::{CompileFailed, Options, Stage, scenario};

const USAGE: &str = "\
Usage:
  moonshot <file.moon> [--dump=STAGE]
                                        Compile to yaYUL assembly on stdout
  moonshot build <file.moon> [-o FILE] [--rope FILE.bin] [--test FILE] [--dump=STAGE]
                                        Compile to yaYUL assembly (stdout unless -o or --rope). It
                                        includes $runtime/runtime.agc: assemble it beside a runtime/
                                        link. A summary of the checks that remain goes to stderr
                                        --rope assembles it with yaYUL, as run does, and writes the
                                        rope (the .bin yaAGC and NASSP load) and its listing beside it
                                        (FILE.lst)
  moonshot run <file.moon> [OPTIONS]    Compile, assemble with yaYUL and run on yaAGC until EXIT.
                                        It says if the program ended in $tests::pass, and fails
                                        if it ended in $tests::fail
  moonshot report <file.moon> [--json]
                                        Compile, and print the build report: the checks that
                                        remain, where they are and why. --json for the same as JSON
  moonshot scenario <file.moon> --from IN.scn [-o OUT.scn] --pad NAME=QUANTITY...
                                        Turn a NASSP scenario flown with Luminary099 into one that
                                        flies the program (docs/nassp.md, 4): the LM's AGC block
                                        keeps the counters and channels, loses Luminary's erasable
                                        and starts at 04000, with the pad load converted from
                                        Luminary's words. Each --pad names a pad var or part of one
                                        and the quantity it loads from: refsmmat, lm.position,
                                        lm.velocity, lm.time, site (RLS) or tland. --luminary FILE
                                        names the yaYUL listing of Luminary099 whose symbols it
                                        reads (default MOONSHOT_LUMINARY, or the one
                                        scripts/install-agc-tools.sh keeps). It prints each pad
                                        number it loads to stderr

--test FILE.test.moon (build, run, report) builds the test build: the program with its test side,
whose `state test ()` the program starts in (docs/testing.md). Without it, the flight build.
--dump=hir|mir|lir prints that layer of the compiler instead of the assembly.
--spread-banks (build, run) spreads the code over the banks, a part a bank in turn, so nearly every
goto and call is far: for testing banking.
--spread-ebanks (build, run, report, scenario) puts every job's workspaces that can go in a switched erasable
bank in one, the next bank in turn: for testing switched erasable.
--verify-analyses (build, run, report) compiles the checks range analysis removed anyway, and the
branches it decided, raising alarm 03077 if the analysis was wrong: a compiler bug.
--poison (build, run, report) writes 52525 at each state's, sub's and run's entry over the words of its
workspace that hold no input: for testing the overlay, which it lays out as the flight build does.

Options for run:
  --print SYMBOL     Print an erasable symbol's value at EXIT (repeatable; default ASSRTVAL, if it has one)
  --timeout SECONDS  Give up if EXIT isn't reached in this much AGC time (default 10)
  --keep             Keep the assembly, listing and rope, and print where they are

run finds yaYUL and yaAGC through MOONSHOT_YAYUL/MOONSHOT_YAAGC, MOONSHOT_AGC_TOOLS, the
repository's .agc-tools/bin (scripts/install-agc-tools.sh) or PATH.";

fn main() {
    if let Err(e) = try_main(std::env::args().skip(1).collect()) {
        match e.downcast_ref::<CompileFailed>() {
            Some(failed) => eprintln!("{failed}"),
            None => eprintln!("Error: {e:#}"),
        }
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
        Some("report") => report(&args[1..]),
        Some("scenario") => scenario(&args[1..]),
        Some(file) if !file.starts_with('-') => build(&args),
        Some(_) => bail!("unrecognised arguments: {}\n\n{USAGE}", args.join(" ")),
    }
}

fn build(args: &[String]) -> anyhow::Result<()> {
    let mut input = None;
    let mut output = None;
    let mut rope = None;
    let mut test: Option<PathBuf> = None;
    let mut dump = None;
    let mut options = Options::default();
    let mut args = args.iter();
    while let Some(arg) = args.next() {
        match arg.as_str() {
            "-o" | "--output" => output = Some(PathBuf::from(args.next().context("-o needs a file name")?)),
            "--rope" => rope = Some(PathBuf::from(args.next().context("--rope needs a file name")?)),
            "--test" => test = Some(PathBuf::from(args.next().context("--test needs a file name")?)),
            other if other.starts_with("--dump=") => {
                let stage = &other["--dump=".len()..];
                dump = Some(Stage::from_name(stage).with_context(|| format!("--dump takes hir, mir or lir, not `{stage}`"))?);
            }
            "--verify-analyses" => options.verify_analyses = true,
            "--poison" => options.poison = true,
            "--spread-banks" => options.spread_banks = true,
            "--spread-ebanks" => options.spread_ebanks = true,
            other if input.is_none() && !other.starts_with('-') => input = Some(PathBuf::from(other)),
            other => bail!("unexpected argument `{other}`\n\n{USAGE}"),
        }
    }

    let input = input.context("build needs a source file")?;
    anyhow::ensure!(
        dump.is_none() || rope.is_none(),
        "--rope assembles the program: it can't be given with --dump"
    );
    let compilation = moonshot::compile_file(&input, test.as_deref(), options)?;
    let text = match dump {
        // A layer that was built is printed even if a later phase failed: that's when it helps.
        Some(stage) => match compilation.dump(stage) {
            Some(text) if !compilation.has_errors() => text,
            Some(text) => {
                print!("{text}");
                return moonshot::assembly(&compilation).map(drop);
            }
            None => return moonshot::assembly(&compilation).map(drop),
        },
        None => {
            let report = compilation.report();
            let text = moonshot::assembly(&compilation)?;
            if let Some(report) = report {
                eprint!("{}", report.summary());
                eprintln!("`moonshot report {}` lists where each check is and why.", input.display());
            }
            text
        }
    };
    if let Some(rope) = &rope {
        write_rope(&input, &text, rope)?;
    }
    match output {
        Some(path) => std::fs::write(&path, text).with_context(|| format!("writing {}", path.display())),
        None if rope.is_some() => Ok(()),
        None => {
            print!("{text}");
            Ok(())
        }
    }
}

/// Assembles `assembly` as `run` does, and copies the rope to `path` and the listing beside it,
/// with the extension `.lst`.
fn write_rope(input: &std::path::Path, assembly: &str, path: &std::path::Path) -> anyhow::Result<()> {
    let name = input.file_stem().and_then(|s| s.to_str()).unwrap_or("program");
    let mut dir = WorkDir::new(name)?;
    let rope = Toolchain::locate()?.assemble(assembly, &dir, name).inspect_err(|_| {
        eprintln!("Files kept in {}", dir.keep().display());
    })?;
    std::fs::copy(&rope.path, path).with_context(|| format!("writing {}", path.display()))?;
    let listing = path.with_extension("lst");
    std::fs::write(&listing, &rope.listing).with_context(|| format!("writing {}", listing.display()))
}

fn run(args: &[String]) -> anyhow::Result<()> {
    let mut input = None;
    let mut symbols = Vec::new();
    let mut seconds = 10.0;
    let mut keep = false;
    let mut test: Option<PathBuf> = None;
    let mut options = Options::default();
    let mut args = args.iter();
    while let Some(arg) = args.next() {
        match arg.as_str() {
            "--print" => symbols.push(args.next().context("--print needs a symbol")?.clone()),
            "--timeout" => {
                seconds = args
                    .next()
                    .context("--timeout needs a number")?
                    .parse()
                    .context("--timeout")?;
            }
            "--keep" => keep = true,
            "--test" => test = Some(PathBuf::from(args.next().context("--test needs a file name")?)),
            "--verify-analyses" => options.verify_analyses = true,
            "--poison" => options.poison = true,
            "--spread-banks" => options.spread_banks = true,
            "--spread-ebanks" => options.spread_ebanks = true,
            other if input.is_none() && !other.starts_with('-') => input = Some(PathBuf::from(other)),
            other => bail!("unexpected argument `{other}`\n\n{USAGE}"),
        }
    }

    let input = input.context("run needs a source file")?;

    let compilation = moonshot::compile_file(&input, test.as_deref(), options)?;
    let assembly = moonshot::assembly(&compilation)?;
    let oracle = YaAgc::new(Toolchain::locate()?);
    let name = input.file_stem().and_then(|s| s.to_str()).unwrap_or("program");
    let mut dir = WorkDir::new(name)?;
    let script = symbols
        .iter()
        .map(String::as_str)
        .fold(Script::to_exit().max_seconds(seconds), Script::read);
    // By default `ASSRTVAL`, if the program has it: only one that calls `$tests::exit_with` does.
    let script = if symbols.is_empty() {
        script.read_if_defined(agc::runtime::ASSRTVAL)
    } else {
        script
    };
    let script = agc::runtime::TEST_END_WORDS.into_iter().fold(script, Script::read_if_defined);

    let result = oracle.toolchain.assemble(&assembly, &dir, name).and_then(|rope| {
        let script = moonshot::timing::marked(&compilation, &rope, script).map_err(anyhow::Error::msg)?;
        oracle.run(&rope, &script)
    });

    if keep || result.is_err() {
        eprintln!("Files kept in {}", dir.keep().display());
    }

    let observation = result?;
    // Every run is timed, as the tests' are (proposal timing, 5.3).
    moonshot::timing::check(&compilation, &observation).map_err(|e| anyhow::anyhow!("timing: {e}"))?;
    let Some(exit) = observation.exit else {
        let why = observation.why_no_exit().map_or(String::new(), |why| format!(": {why}"));
        bail!("did not reach EXIT within {seconds} s of AGC time{why}");
    };
    let printed = observation
        .symbols
        .iter()
        .filter(|(symbol, _)| !agc::runtime::TEST_END_WORDS.contains(&symbol.as_str()));
    for (symbol, value) in printed {
        println!("{symbol} = {value}");
    }
    eprintln!("EXIT at cycle {exit}");
    match observation.test_end().map_err(anyhow::Error::msg)? {
        Some(fail @ agc::runtime::TestEnd::Fail { .. }) => bail!("the program ended in `goto {fail}`"),
        Some(pass) => eprintln!("ended in `goto {pass}`"),
        None => {}
    }
    Ok(())
}

fn report(args: &[String]) -> anyhow::Result<()> {
    let mut input = None;
    let mut json = false;
    let mut test: Option<PathBuf> = None;
    let mut options = Options::default();
    let mut args = args.iter();
    while let Some(arg) = args.next() {
        match arg.as_str() {
            "--json" => json = true,
            "--test" => test = Some(PathBuf::from(args.next().context("--test needs a file name")?)),
            "--verify-analyses" => options.verify_analyses = true,
            "--poison" => options.poison = true,
            "--spread-banks" => options.spread_banks = true,
            "--spread-ebanks" => options.spread_ebanks = true,
            other if input.is_none() && !other.starts_with('-') => input = Some(PathBuf::from(other)),
            other => bail!("unexpected argument `{other}`\n\n{USAGE}"),
        }
    }

    let input = input.context("report needs a source file")?;
    let report = moonshot::report(&moonshot::compile_file(&input, test.as_deref(), options)?)?;
    print!("{}", if json { report.json() } else { report.text() });
    Ok(())
}

fn scenario(args: &[String]) -> anyhow::Result<()> {
    let mut input = None;
    let mut from = None;
    let mut output = None;
    let mut listing = None;
    let mut map = Vec::new();
    let mut options = Options::default();
    let mut args = args.iter();
    while let Some(arg) = args.next() {
        match arg.as_str() {
            "--from" => from = Some(PathBuf::from(args.next().context("--from needs a scenario")?)),
            "-o" | "--output" => output = Some(PathBuf::from(args.next().context("-o needs a file name")?)),
            "--luminary" => listing = Some(PathBuf::from(args.next().context("--luminary needs a listing")?)),
            "--pad" => {
                let pair = args.next().context("--pad needs NAME=QUANTITY")?;
                let (name, quantity) = pair
                    .split_once('=')
                    .with_context(|| format!("--pad {pair}: write NAME=QUANTITY"))?;
                map.push((name.to_string(), quantity.to_string()));
            }
            "--spread-ebanks" => options.spread_ebanks = true,
            other if input.is_none() && !other.starts_with('-') => input = Some(PathBuf::from(other)),
            other => bail!("unexpected argument `{other}`\n\n{USAGE}"),
        }
    }

    let input = input.context("scenario needs a source file")?;
    let from = from.context("scenario needs --from SCENARIO.scn")?;
    let listing = match listing {
        Some(path) => path,
        None => Toolchain::luminary_listing()?,
    };
    let luminary = scenario::Luminary::from_listing(
        &std::fs::read_to_string(&listing).with_context(|| format!("reading {}", listing.display()))?,
    )
    .with_context(|| listing.display().to_string())?;
    let text = std::fs::read_to_string(&from).with_context(|| format!("reading {}", from.display()))?;
    let report = moonshot::report(&moonshot::compile_file(&input, None, options)?)?;
    let memory = scenario::lm_memory(&text)?;
    let loaded = scenario::pad_load(&report.pad, &map, &luminary, &memory)?;
    for l in &loaded {
        let words: Vec<String> = l.words.iter().map(|(a, v)| format!("EMEM{a:04o} {v:05o}")).collect();
        let unit = if l.unit.is_empty() {
            String::new()
        } else {
            format!(" {}", l.unit)
        };
        eprintln!("{} = {}{unit} ({}): {}", l.name, l.value, l.from, words.join(", "));
    }
    let words: Vec<(u16, u16)> = loaded.iter().flat_map(|l| l.words.iter().copied()).collect();
    let converted = scenario::convert(&text, &words)?;
    match output {
        Some(path) => std::fs::write(&path, converted).with_context(|| format!("writing {}", path.display())),
        None => {
            print!("{converted}");
            Ok(())
        }
    }
}

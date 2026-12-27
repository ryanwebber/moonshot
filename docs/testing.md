# Testing

```bash
scripts/install-agc-tools.sh   # once: builds yaYUL and yaAGC into .agc-tools/bin (~10s)
cargo test
```

## What runs

- **Unit tests** in each crate under `crates/` (parser, label generation, debugger transcript parsing, ones'
  complement decoding).
- **`crates/moonshot/tests/programs.rs`** has one test per program in `tests/programs/`, named `program::<file>`
  (`crates/moonshot/build.rs` generates them, so `cargo test nested_calls` runs one). Each program says in its leading
  `//` comments what should happen:

  | Header | Meaning |
  | --- | --- |
  | `// expect: ASSRTVAL = 3` | Compile, assemble with yaYUL, run on yaAGC until `EXIT`, and read the erasable as a signed single-precision word. Repeat the line to check several symbols. |
  | `// expect-error: TEXT` | Compiling must fail with an error containing `TEXT`. |
  | `// expect-timeout: SECONDS` | The program must *not* reach `EXIT` in time. |

  Programs run in parallel, each in its own temporary directory with a 10 s limit, so a program
  that never reaches `EXIT` fails instead of hanging. On failure the directory (assembly, listing,
  rope) is kept and its path printed. Each program is also compiled twice, and the two outputs must
  be identical.
- **`examples_compile`**: everything in `examples/` must compile.

To add a test, drop a `.moon` file into `tests/programs/`; there's no list to update. Programs
report a result with `$tests::exit_with(value: …)`, which stores it in `ASSRTVAL` and jumps to
`EXIT`.

## Without yaYUL and yaAGC

The suite fails if it can't find the tools: a green run means the programs really ran. To run
only the compile-time checks, set `MOONSHOT_SKIP_AGC=1`.

The tools are found, in order, through `MOONSHOT_YAYUL` / `MOONSHOT_YAAGC`,
`MOONSHOT_AGC_TOOLS` (a directory), the repository's `.agc-tools/bin`, then `PATH`.

## Trying a program by hand

```bash
cargo run -- run examples/dsky.moon                 # ASSRTVAL = 3 (octal 00003)
cargo run -- run prog.moon --print ASSRTVAL --print KEY --keep
cargo run -- build prog.moon -o prog.agc
```

## Virtual AGC version

`scripts/virtualagc.env` pins the Virtual AGC commit and the sha256 of its source tarball. To
move to a newer one, change both, run `scripts/install-agc-tools.sh` (it rebuilds when the pin
changes) and `cargo test`. CI caches the build keyed on that file.

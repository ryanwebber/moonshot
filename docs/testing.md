# Testing

```bash
scripts/install-agc-tools.sh   # once: builds yaYUL and yaAGC into .agc-tools/bin (~10s)
cargo test
```

## What runs

- **Unit tests** in each crate under `crates/` (parser, label generation, debugger transcript parsing, ones'
  complement decoding, test headers).
- **`crates/moonshot/tests/programs.rs`** has one test per program in `tests/programs/`, named `program::<file>`
  (`crates/moonshot/build.rs` generates them, so `cargo test nested_calls` runs one). Each program says in its leading
  `//` comments what should happen:

  | Header | Meaning |
  | --- | --- |
  | none | Compile, assemble, run on yaAGC until `EXIT`, which it must reach through `goto $tests::pass`. |
  | `// expect: ASSRTVAL = 3` | Compile, assemble with yaYUL, run on yaAGC until `EXIT`, and read the erasable as a signed single-precision word. Repeat the line to check several symbols. |
  | `// expect-error: TEXT` | Compiling must fail, and the rendered diagnostics must contain `TEXT`. |
  | `// expect-error: 5:5 error[E0002]: unexpected` | Compiling must fail with an error whose primary span starts at line 5, column 5, and whose first line (`error[CODE]: message`) contains the text. |
  | `// expect-timeout: SECONDS` | The program must *not* reach `EXIT` within `SECONDS` of AGC time. |
  | `// expect-alarm: 03005` | The run must leave these alarm codes (octal, up to three) in `FAILREG`, `FAILREG1` and `FAILREG2`, in that order, and zeros after them. With no `expect-alarm`, all three must be zero. It can be combined with `expect:`. `expect: PROGLITE = -16127` checks the PROG light is lit (`OCT 40400` in the lights word). |
  | `// restart-at: count.body, hit 3` | A restart test (semantics 16.6): besides the normal run, run once more with a GOJAM forced the 3rd time the program reaches the point, and still meet the `expect:` lines. `, after 200 cycles` puts the GOJAM that many MCTs later (into a wait, or the middle of a save routine). The GOJAM must happen. Repeat the line for more runs, one GOJAM each; ` # text` after it is a comment. Points are below. |
  | `// on-error: continue` | Compile under this error policy, `abort` or `continue` (the compiler's `--on-error`). Any other value fails the test. Without it, `abort`. |

  Whatever the header says, a run that ends in `goto $tests::fail(code: n)` fails the test, and
  the failure says `ended in `goto $tests::fail(code: n)``. The `restart-at:` runs and the
  sweep check it the same way, so a test with no `expect:` lines can have `restart-at:` lines:
  each run must still end in `$tests::pass`.

  A `restart-at:` point is one the compiler names for each state `s`, or a runtime label in
  capitals (`WAKER`: a `goto … after`'s wait is over and the job not yet woken). The compiler's
  (`crates/compiler/src/points.rs`), which `Compilation::restart_points` lists with their
  labels, are three for each state: `s.entry` (the state's first instruction, its only restart
  point, where `wait` and `wait_until` wait), `s.body` (each `goto` or `done` in the body, counted
  together, once the `goto`'s arguments are worked out: the body's work is done
  and none of it saved) and `s.save` (the save routines that enter `s`, from any state, the save
  pending). A program with a `goto abort` has two more, `abort.entry` (the abort state's entry)
  and `abort.save` (the save routines of its `goto abort`s). `after N cycles` from a `save` hit
  lands inside the routine, which copies the arguments in order.
  Restart programs go in `tests/programs/restart/`, tests named `restart::<file>`. Each one is
  also swept (`sweep::sweep_program` in `crates/moonshot/tests/sweep`): run once for each cycle from power-up to `EXIT` with a
  GOJAM at that cycle, it must still meet its `expect:` lines (or end in `$tests::pass`). By default the sweep is a smoke
  test, every 64th cycle and 4 either side of each hit of the program's points and the
  restart-path labels, plus the cycle of each `restart-at:` line's GOJAM, so the hand-picked
  lines can't drift out of the sweep when codegen moves them; `MOONSHOT_SWEEP=full` runs every
  cycle. A GOJAM before power-up's fresh start has set the phase tables may leave alarm 01107,
  which the sweep doesn't count against the program: it drops it, and moves the program's own
  alarms up a word (exact for up to two). Keep restart programs short in cycles: a
  full sweep is a run per cycle. `the_sweep_fails_a_runtime_that_forgets_pending_saves` sweeps
  `ex16_6` against a runtime without the save-pending check, and must see it fail, its own
  mid-save `restart-at:` line included (Checkpoint D).

  Repeat `expect-error:` for a program with several errors: each line must match. A program
  that must fail also has a snapshot of its rendered diagnostics beside it, `<name>.stderr`, and
  the output must match it exactly. After changing a message, run
  `MOONSHOT_BLESS=1 cargo test` to rewrite the snapshots, and review the diff.

  The tests go through `crates/harness`: `TestPlan` reads the header, the test adapts the
  compiler's `Compilation` into the harness's `CompileOutcome` (the harness doesn't depend on the
  compiler), and the `YaAgc` oracle runs the rope and returns an `Observation`: the cycle it
  reached `EXIT`, the symbols, restarts and their alarms, breakpoint hits, and every output-channel
  write. Runs use the patched yaAGC's `--fast`, so time limits are AGC time and cost a fraction of
  it in wall-clock time. Programs that run without `expect-timeout` get 10 s of AGC time.

  Each run prints the cycle at which it reached `EXIT` and writes it to
  `target/tmp/cycles/<name>.txt`. On failure the program's directory (assembly, listing, rope,
  I/O log) is kept and its path printed, with the debugger transcript. Each program is also
  compiled twice, and the two outputs must be identical. A program that runs is run a second
  time compiled with `--verify-analyses` (architecture 10), and must meet its header the same
  way: alarm 03077 there means range analysis removed a check, or decided a branch, wrongly.
- **`crates/harness/tests/yaagc_patches.rs`**: one or more tests per yaAGC patch, on small
  hand-written programs in `crates/harness/tests/agc/`. Each fails on an unpatched yaAGC.
- **`crates/harness/tests/arith_machine.rs`**: `agc::arith::machine` against yaAGC. One program
  per instruction runs 80 random cases, and every word each one leaves is compared. Set
  `MOONSHOT_SEED=<n>` for another seed (loop over seeds for a longer sweep); `MOONSHOT_CASES` runs
  fewer cases.
- **`crates/moonshot/tests/differential.rs`**: random typed arithmetic from `harness::generate`,
  and comparisons of it, compiled and run, against `agc::arith::fixed`. Each seed is one program
  that stores its results (1 or 0 for a comparison) in the test words, with `expect:` headers from
  the model. Its operations may overflow, divide by zero or narrow too far, checked, `saturate`d
  or `wrap`ped: it runs under `on-error: continue`, and the model gives the saturated
  results and an `expect-alarm:` header. A program is cut to
  fewer cases until its code fits in 900 words, so that it fits in bank 05 beside the template.
  `cargo test` runs seeds 0 to 47 in about two seconds; `MOONSHOT_SEED=<n>` starts elsewhere and
  `MOONSHOT_PROGRAMS=<n>` runs more (3000 take about 1.5 minutes). A program that fails, or makes the compiler panic, is saved as
  `tests/generated/seed_<n>.moon`, and `saved_programs` runs everything saved there on every
  `cargo test`. Once the bug is fixed, keep the program as a regression or move it into
  `tests/programs/`. If the model was wrong, fix it and regenerate the program.
- **`crates/harness/tests/runtime.rs`**: the runtime in `runtime/`, on hand-written programs in
  `tests/runtime/` ([runtime.md](runtime.md) section 7). Its GOJAM sweep forces a restart at one
  cycle a run. By default it runs a smoke test: every 64th cycle, and 4 cycles either side of each
  hit of a restart-path label (`ENDRSTRT`, `SAVE`, `PHSCHNGX`, `TASKOVER`, `ENDOFJOB`) in an
  undisturbed run. Set `MOONSHOT_SWEEP=full` to run every cycle; CI does. The harness's
  `sweep::cycles` picks the cycles, for any other sweep.
- **`example::<name>`**: each program in `examples/` is a program test that must also compile
  with no warnings and run to an `expect:` result or `$tests::pass`; an example that quotes its build report
  (`//     Checks remaining:` …) must quote what the compiler reports. `examples_are_in_the_readme`
  fails if `examples/README.md` doesn't link every example, and `time_to_ground_is_semantics_16_1`
  if that example and semantics.md 16.1 differ. `semantics_16_7_is_what_the_goto_becomes` fails if
  16.7's listing isn't what the compiler makes of `tests/programs/restart/ex16_2.moon`'s `goto`,
  but for the names of labels and addresses (and the two lines that copy 16.2's shared data,
  which it names).

To add a test, drop a `.moon` file into `tests/programs/`; there's no list to update. A program
that checks things for itself ends in `goto $tests::pass;` when they hold, and in
`goto $tests::fail(code: n);` at each one that doesn't, with its own `n` (a constant, 1 to
16383), so the failure says which check it was. Both are states: a `goto` to one ends the
program like `done` (only a state can `goto` them, and nothing can follow one: no `then`, `else`
or `..`). They record how it ended in `TESTEND` and `TESTFAIL` (1 for pass; 2 and the code for
fail; zeros if neither ran), written together with one `DXCH`, so a restart never finds one
without the other, and `moonshot run` reads them: it says when a program ended in
`$tests::pass`, and fails with the code when it ended in `$tests::fail`. Use them instead of a
test word set only to signal a failure. Programs also report a result with `$tests::exit_with(value: …)`, which stores it in `ASSRTVAL` and jumps to
`EXIT`. For numbers that aren't `int`s, `$tests::set_raw(slot: n, value: e)` stores the words
of `e` (one for an `sp`, two for a `dp`, upper first) in the test words `TESTW0` to `TESTW15`
from `TESTWn` on, and `// expect: TESTWn = N` reads each word as a signed integer: a value's raw
units, not the value. A `dp`'s words agree in sign, but its upper word can be −0 or +0 for a
small negative value, so a test that doesn't know which compares the decoded value.

## Writing AGC test code by hand

Two things in yaAGC catch hand-written programs out:
- **`CS` counts as a `TC` for the TC trap.** A loop of `CS X` / `TCF loop` trips it within about
  10 ms and the AGC restarts. Use `CA`.
- **Fill the whole interrupt vector table** (04000 to 04053). An interrupt you didn't expect, such
  as DOWNRUPT, otherwise lands in whatever code follows the vectors.

And in yaYUL, and its symbols in the debugger:
- **The last two words of every fixed bank are its checksum** (05776 and 05777 in bank 02).
  yaYUL writes them over whatever was assembled there, without a warning. Keep code and constants
  below them.
- **`SU`, `DV`, `TS`, `LXCH`, `DAS` and the other erasable-only instructions take a 10-bit
  address.** A constant in fixed memory is "Operand out of range": copy it to erasable first.
- **A plain `TC` into another switched bank assembles without a word.** It jumps to the same
  address in the current bank. Call across banks with `BANKCALL`.
- **A breakpoint can't be set on a label defined with `EQUALS`** (yaAGC's debugger says "Illegal
  syntax for break"), so the harness can't stop at one. Put the point on an instruction.

## Without yaYUL and yaAGC

The suite fails if it can't find the tools: a green run means the programs really ran. To run
only the compile-time checks, set `MOONSHOT_SKIP_AGC=1`.

The tools are found, in order, through `MOONSHOT_YAYUL` / `MOONSHOT_YAAGC`,
`MOONSHOT_AGC_TOOLS` (a directory), the repository's `.agc-tools/bin`, then `PATH`.

## Trying a program by hand

```bash
cargo run -- run examples/units.moon                # ASSRTVAL = 105 (octal 00151)
cargo run -- run prog.moon --print ASSRTVAL --print FAILREG --keep
cargo run -- build prog.moon -o prog.agc
```

## Virtual AGC version

`scripts/virtualagc.env` pins the Virtual AGC commit and the sha256 of its source tarball. To
move to a newer one, change both, run `scripts/install-agc-tools.sh` (it rebuilds when the pin
changes) and `cargo test`. CI caches the build keyed on that file.

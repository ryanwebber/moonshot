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
  | `// expect-alarm: 03005` | The run must leave these alarm codes (octal, up to three) in `FAILREG`, `FAILREG1` and `FAILREG2`, in that order, and zeros after them. With no `expect-alarm`, all three must be zero. It can be combined with `expect:`. |
  | `// expect-lamps: PROG` | At `EXIT` the runtime's lights word (`DSPTAB +11D`) must light exactly these lamps, whether or not `DSPOUT` has sent them to the DSKY yet: `PRIODISP`, `NODAP`, `VEL`, `NOATT`, `ALT`, `GIMBAL`, `TRACKER`, `PROG`, or `none`. |
  | `// keys: V35E` | Press these DSKY keys, one every 0.2 s from 0.1 s in (`key-gap:` changes the gap): digits, `V`erb, `N`oun, `E`nter, `C`lear, `R`eset, `K`ey release, `+`, `-`, each a code on channel 015 and a KEYRUPT1, and `P`ro, channel 032 bit 14 held at 0 for 0.15 s, past one 120 ms tick. Spaces are ignored. Two PROs in a row need a `key-gap:` of 0.3 s or more. |
  | `// keys: at 33s +00500E` | Press these keys from 33 s in, one a `key-gap:` from then on; the `keys:` lines after it follow them. Pinball takes 8 keys at once, then one each 1.08 s (its key bucket), and queues 16 past that: a long entry at the default gap needs `key-gap: 1s`, and one that must come after something the program does (a flash) needs `at`. |
  | `// expect-dsky: VERB 35` | At the end of the run the DSKY (channel 010 as DSPOUT drove it) must show this: `PROG`, `VERB`, `NOUN` two digits, `R1`..`R3` a sign (`+`, `-`, `_`) and five digits, `_` a blank digit, or `blank` for the whole field. Repeat the line for more fields. |
  | `// expect-lights: OPRERR` | At the end of the run, channel 011's last write must light exactly these of the DSKY's lights there: `UPLINK`, `KEYREL`, `FLASH` (VERB and NOUN flashing), `OPRERR`, or `none`. |
  | `// expect-channel: 11 30000 20000` | At the end of the run, the last write to this output channel, masked, must be the value (all octal; +0 if nothing wrote it): here the descent engine off, bit 14 of channel 011 and not bit 13. Repeat the line for more channels or bits. |
  | `// pad: TLAND = 60_000cs` | Load the pad var `TLAND` before every run, as the ground would (docs/proposals/pad-load.md): the value is written as the var's first value would be, and the compiler turns it into words at the report's addresses, which the harness pokes (yaAGC patch 0024) at the start and after each `reset`. A program that runs needs a line for each of its pad vars; a missing one fails the test, naming the var. |
  | `// restart-at: count.body, hit 3` | A restart test (semantics 16.6): besides the normal run, run once more with a GOJAM forced the 3rd time the program reaches the point, and still meet the `expect:` lines. `, after 200 cycles` puts the GOJAM that many MCTs later (into a wait, or the middle of a save routine). The GOJAM must happen. Repeat the line for more runs, one GOJAM each; ` # text` after it is a comment. Points are below. |
  | `// sweep-allowance: 3.6x # why` | The restart sweep may spend this many times its budgets, for a program whose runs after a GOJAM must go far past the undisturbed run's `EXIT` (a load keyed again waits on the key bucket). Say why after ` #`, and give the least that passes, so that more growth still fails. |

  Whatever the header says, a run that ends in `goto $tests::fail(code: n)` fails the test, and
  the failure says `ended in `goto $tests::fail(code: n)``. The `restart-at:` runs and the
  sweep check it the same way, so a test with no `expect:` lines can have `restart-at:` lines:
  each run must still end in `$tests::pass`.

  A `restart-at:` point is one the compiler names for each state `s`, or a runtime label in
  capitals (`T3WAKE`: a job's wait is over and the job not yet woken). The compiler's
  (`crates/compiler/src/points.rs`), which `Compilation::restart_points` lists with their
  labels, are three for each state: `s.entry` (the state's first instruction, its only restart
  point, where `wait` and `wait_until` wait), `s.body` (each `goto` or `done` in the body, counted
  together, once the `goto`'s arguments are worked out: the body's work is done
  and none of it saved) and `s.save` (the save routines that enter `s`, from any state, the save
  pending). `after N cycles` from a `save` hit
  lands inside the routine, which copies the arguments in order. A state in a job's block is
  named after the job, `ROD.hold.entry`, and a module-level state reached from a job other than
  `MAIN` is that job's copy, `ROD::shared.entry`; arms are `caller.then.exit`.
  Restart programs go in `tests/programs/restart/`, tests named `restart::<file>`. Each one is
  also swept, poisoned (`sweep::sweep_program` in `crates/moonshot/tests/sweep`): run many times from power-up to `EXIT`, each
  with a GOJAM at one instruction, it must still meet its `expect:` lines (or end in `$tests::pass`). Which instructions
  is below ([Restart sweeps](#restart-sweeps)); the GOJAM of each `restart-at:` line is always one of them, so the
  hand-picked lines can't drift out of the sweep when codegen moves them. `MOONSHOT_SWEEP=full` sweeps each in
  every layout: placed as it is, spread over the banks (`--spread-banks`) so GOJAMs land in far transfers and far
  returns, and unpoisoned where poisoning moved the overlay. A sampled sweep sweeps one layout, picked by the
  program's name. Keep restart programs short in cycles: a full sweep is a run per instruction, each to `EXIT`, so
  its cost grows with the square of the program's length, and a program over the sweep's budget fails: before the runs, on the undisturbed run's length, and after them, on the cycles they ran, a sampled sweep's scaled to the full one it stands for. `the_sweep_fails_a_runtime_that_forgets_pending_saves` sweeps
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
  I/O log) is kept and its path printed, with the debugger transcript.

  Every run is also timed (`moonshot::timing`, timing.md 5.3). yaAGC logs each arrival at one
  of the build's marks (each segment's start, loop head, runtime call and its return), and each
  step between two marks of a job, less what counters and interrupts took, must take at most the
  analysis's bound for that piece. A job's steps from a segment's start must take at most the
  segment's WCET, and a yield to another job at most the yield's piece. A step the analysis
  doesn't have fails, but for a call that may not return to a job's next start. Each inhibited
  stretch must hold interrupts off, run no interrupt, and take at most its bound. A restart cuts
  short what's under way, and checking starts again at the first job's resumed segment (the
  runtime's restart code before it, `REDOSAVS`'s saves included, isn't timed): a segment cut
  short, or one reached only after a restart, is marked so. The restart sweep's runs, the cost
  tests in `programs.rs` and `moonshot run` are timed the same way. Each run writes what it
  measured beside each bound to `target/tmp/timing/programs/`, one file a run named for the
  program's path (`tests-programs-restart-ex16_2-verified-restart1.json`), and
  `scripts/timing-coverage.sh` lists the segments no run reached (`--pieces` for pieces, yields
  and stretches too), or with `--tight` those some run took exactly their bound for.
  `each_undercount_fails_a_program_where_pinned` builds a program with
  `Options::wcet_mutation` undercounting one way, and checks the timing failure it pins.

  Each program is also
  compiled twice, and the two outputs must be identical. Its runs are compiled with `--poison`
  (architecture 10): each body's entry writes `52525` over the workspace words not live there,
  so a word the overlay shared wrongly reads as poison; a restart program is also swept
  unpoisoned, one of its layouts above. `the_overlay_s_rules_each_fail_a_program_broken` compiles one restart program
  per overlay rule with `Options::mutation` breaking that rule, and checks that the overlay
  verifier refuses it and that the program then fails at run time (memory.md 5). A program that runs is run a second time compiled with `--verify-analyses`
  (architecture 10) and spread over the banks, and must meet its header the same way, its
  `restart-at:` lines too: alarm 03077 there means
  range analysis removed a check, or decided a branch, wrongly.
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
  or `wrap`ped: it runs in a job of its own with `on_error: OnError::Continue`, and the model
  gives the saturated results and an `expect-alarm:` header. A program is cut to fewer cases until it fits in fixed memory (no E0819).
  `cargo test` runs seeds 0 to 47 in about two seconds; `MOONSHOT_SEED=<n>` starts elsewhere and
  `MOONSHOT_PROGRAMS=<n>` runs more (3000 take about 1.5 minutes). A program that fails, or makes the compiler panic, is saved as
  `tests/generated/seed_<n>.moon`, and `saved_programs` runs everything saved there on every
  `cargo test`. Once the bug is fixed, keep the program as a regression or move it into
  `tests/programs/`. If the model was wrong, fix it and regenerate the program.
- **`crates/harness/tests/runtime.rs`**: the runtime in `runtime/`, on hand-written programs in
  `tests/runtime/` ([runtime.md](runtime.md) section 8).
- **`crates/harness/tests/scheduler.rs`**: the scheduler (`runtime/sched/`, [runtime.md](runtime.md)
  section 7), on the `tests/runtime/jobs-*.agc` programs. Its GOJAM sweeps force a restart at
  one instruction a run, chosen as below.
- **`example::<name>`**: each program in `examples/` is a program test that must also compile
  with no warnings and run to an `expect:` result or `$tests::pass`; an example that quotes its build report
  (`//     Checks remaining:` …) must quote what the compiler reports. `examples_are_in_the_readme`
  fails if `examples/README.md` doesn't link every example, and `time_to_ground_is_semantics_16_1`
  if that example and semantics.md 16.1 differ. `semantics_16_7_is_what_the_goto_becomes` fails if
  16.7's listing isn't what the compiler makes of `tests/programs/restart/ex16_2.moon`'s `goto`,
  but for the names of labels and addresses (and the two lines that copy 16.2's shared data,
  which it names).
- **A flight program and its test side.** A program that flies (examples/p66.moon) keeps its test
  apart, in `<name>.test.moon` beside it: the header, the jobs that check the run, and `state test
  ()`. The flight build is the program alone; the test build, `--test <name>.test.moon` to
  `moonshot build`, `run` or `report`, joins the test side's items to the program's module (they
  see each other's names) and makes `MAIN` go to `test` instead of `main`, so `test` starts the
  checking jobs and goes to `main`. The flight code is the same in both. `example::<name>` tests
  an example with a test side in its test build, and checks that its flight build compiles with
  no warnings and has none of `$tests`' words (`ASSRTVAL`, `TESTEND`, `TESTFAIL`, the slots).
  When every job has ended, the tests stop at `EXIT`; the rope goes on to P00, PROG 00, with the
  DSKY live (`a_finished_program_goes_to_p00_with_the_dsky_live`).

To add a test, drop a `.moon` file into `tests/programs/`; there's no list to update. A program
that checks things for itself ends in `goto $tests::pass;` when they hold, and in
`goto $tests::fail(code: n);` at each one that doesn't, with its own `n` (a constant, 1 to
16383), so the failure says which check it was. Both are states: a `goto` to one ends the
program like `done` (only a state can `goto` them, and nothing can follow one: no `then`, `else`
or `..`). They record how it ended in `TESTEND` and `TESTFAIL` (1 for pass; 2 and the code for
fail; zeros if neither ran), written together with one `DXCH`, so a restart never finds one
without the other, and `moonshot run` reads them: it says when a program ended in
`$tests::pass`, and fails with the code when it ended in `$tests::fail`. Each ends only the job
that went to it: an armed task or another job keeps the program from `EXIT`, so disarm and stop
them first. A run that went to `$tests::pass` and timed out says so, in the test's failure and in
`moonshot run`'s. Use them instead of a test word set only to signal a failure. Programs also report a result with `$tests::exit_with(value: …)`, which stores it in `ASSRTVAL` and jumps to
`EXIT`. For numbers that aren't `int`s, `$tests::set_raw(slot: n, value: e)` stores the words
of `e` (one for an `sp`, two for a `dp`, upper first) in the test words `TESTW0` to `TESTW15`
from `TESTWn` on, and `// expect: TESTWn = N` reads each word as a signed integer: a value's raw
units, not the value. A program has only the test words its code names (`TESTW0` up to the last
one `set_raw` writes), and the harness reads each by its label. A `dp`'s words agree in sign, but its upper word can be −0 or +0 for a
small negative value, so a test that doesn't know which compares the decoded value.

## Restart sweeps

A sweep (`harness::sweep`) first runs the program undisturbed with yaAGC's `trace` on, which
lists every instruction it begins: its cycle and its address (Z, and the bank when Z is in
switched memory). A GOJAM at a cycle comes at the first instruction at or after it, so a sweep
restarts at instructions, not cycles: every cycle inside one instruction gives the same run.
`sweep::plan` picks them:

- **By default** (`cargo test`), a sample by place in the code: one GOJAM at each address the
  run executed, at one of the times it did drawn with a seeded generator; the instruction at
  each hit of the program's points and the runtime's restart-path labels (`sweep::NEAR`:
  `RSTGO`, `SAVE`, `OWNWORD`, `SLEEPJOB`, `CHANJOB`, `TMRLINK`, `T3RUPT`, `TASKOVER`,
  `ENDOFJOB`) and the one either side of it; and each `restart-at:` line's GOJAM. Every
  address gets a GOJAM, and the sample comes to 15% to 60% of a program's instructions (a
  loop's addresses run many times, straight-line code once). The seed comes from the sweep's
  name, so every `cargo test` runs the same GOJAMs. A failing sweep's message names its seed
  (`… seed 1828050350292054814 (MOONSHOT_SWEEP_SEED=1828050350292054814 replays it)`) and the
  cycle of each failing GOJAM; a passing one shows its seed only with `-- --nocapture`.
- **`MOONSHOT_SWEEP_SEED=<n>`** samples with another seed. A seed that isn't a number, or a
  `MOONSHOT_SWEEP` other than `full` or `random`, panics rather than run the default sample.
- **`MOONSHOT_SWEEP=random`** draws a new seed for each sweep, printed as above. Loop it for a
  soak run (`while MOONSHOT_SWEEP=random cargo test restart; do :; done`).
- **`MOONSHOT_SWEEP=full`** restarts at every instruction: the exhaustive sweep, about four times
  the runs of the sample. Run it before merging any change to the runtime (`runtime/`) or to
  how saves, restarts, phases or waits lower, and as a soak run. It takes about five minutes on
  this Mac's 18 cores. CI runs it on every push, in its own Ubuntu job (`full-sweep`), beside
  the default run on Ubuntu and macOS: the default seed is fixed, so only this run reaches the
  visits the sample skips.

`the_sweep_fails_a_runtime_that_forgets_pending_saves` is the check on the sample: with the
save-pending check taken out of the runtime, the default sweep of `ex16_6` must fail, and does,
under every seed tried (2 to 5 of the 8 GOJAMs the full sweep fails; the one GOJAM an address
catches it alone).

## Writing AGC test code by hand

Two things in yaAGC catch hand-written programs out:
- **`CS` counts as a `TC` for the TC trap.** A loop of `CS X` / `TCF loop` trips it within about
  10 ms and the AGC restarts. Use `CA`.
- **Fill the whole interrupt vector table** (04000 to 04053). DOWNRUPT comes every 20 ms (patch
  0034), and an interrupt without its vector lands in whatever code follows the vectors.

And in yaYUL, and its symbols in the debugger:
- **The last two words of every fixed bank are its checksum** (05776 and 05777 in bank 02).
  yaYUL writes them over whatever was assembled there, without a warning. Keep code and constants
  below them.
- **`SU`, `DV`, `TS`, `LXCH`, `DAS` and the other erasable-only instructions take a 10-bit
  address.** A constant in fixed memory is "Operand out of range": copy it to erasable first.
- **A plain `TC` into another switched bank assembles without a word.** It jumps to the same
  address in the current bank. Call across banks with `BANKCALL`, or the compiler's far transfer
  (`EXTEND; DCA` a `2FCADR`; `DXCH FBANK`).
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
cargo run -- report examples/p66.moon --test examples/p66.test.moon   # the test build
```

## Virtual AGC version

`scripts/virtualagc.env` pins the Virtual AGC commit and the sha256 of its source tarball. To
move to a newer one, change both, run `scripts/install-agc-tools.sh` (it rebuilds when the pin
changes) and `cargo test`. CI caches the build keyed on that file.

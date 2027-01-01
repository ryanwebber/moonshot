# Moonshot

A language and compiler for the Apollo Guidance Computer. A hobby project, started to learn the
AGC and its software.

A Moonshot program is states, jobs, tasks and programs. They run on a runtime built from
Luminary, the LM's flight software: its interpreter, pinball (the DSKY), alarms and interrupt
handlers, with a scheduler of Moonshot's own for jobs, tasks and restarts. The compiler
checks what the AGC's programmers checked by hand: units and scales, overflow, restart safety (a
restart never runs a committed action twice or sees a half-made save), one writer for each
variable and output, timing and load, and that the program fits in fixed and erasable memory.
What it can't prove it reports. It writes yaYUL assembly; the rope runs on yaAGC, and is built to
fly the LM in NASSP (Orbiter's Apollo add-on).

What runs today:
- the language in [docs/semantics.md](docs/semantics.md): `sp`/`dp` fixed point with scales and
  units, checked arithmetic, ranged types, records, enums, `Option`, vectors and matrices on
  Luminary's interpreter, states and restarts, jobs, tasks, programs and aborts, the DSKY;
- analyses for restart safety, one writer, range, worst-case time, load and response time, and
  memory, with erasable overlaid between states and programs that never run together, and code
  placed over the fixed banks;
- a build report (text or JSON) of the checks that remain, memory, timing, load and what the
  compiler trusts;
- flight code: P66 (rate of descent) and P63 descent guidance, SERVICER navigation on the PIPAs
  and landing radar, a DAP on T5 with the RCS jets and trim gimbal, the downlist, flown in
  yaAGC against the harness's model of the LM and the Moon.

Still to come: flying in NASSP itself, and P64's approach to the P66 handover
([docs/nassp.md](docs/nassp.md)).

## Example

A small descent-engine burn, from [examples/states.moon](examples/states.moon): a program is
states the job moves between, a state is its parameters (what a restart keeps), and a wait is a
state of its own.

```
state main () {
    goto ullage(steps: 4);
}

// The ullage jets settle the propellant for a second before the engine lights.
state ullage (steps: int) {
    let lit = $clock::now() + 1s;
    goto wait_until(time: lit) then goto burn(left: steps, lit: lit, delivered: 0);
}

// Each half-second step delivers 3 units of impulse.
state burn (left: int, lit: time, delivered: int) {
    if left == 0 {
        // Four steps of half a second: two seconds after the engine lit, give or take a little.
        let burned = $clock::now() - lit;
        if burned < 2s or burned > 210cs {
            alarm(0o1);
        }
        goto shutdown(impulse: delivered);
    }
    goto wait(for: 50cs) then goto burn(left: left - 1, delivered: delivered + 3, ..);
}

state shutdown (impulse: int) {
    $tests::exit_with(value: impulse);
    done;
}
```

[examples/](examples/README.md) has one tested program per feature, meant to be read in order,
up to [p66.moon](examples/p66.moon), [servicer.moon](examples/servicer.moon) and
[descent.moon](examples/descent.moon).

## Building

The compiler is Rust (edition 2024, 1.85 or newer); `rust-toolchain.toml` pins the release CI
uses, so clippy says the same here and there. It has no dependencies from crates.io beyond
`anyhow`, `lalrpop` and `indoc`.

The [yaYUL](https://www.ibiblio.org/apollo/yaYUL.html) assembler and the
[yaAGC](https://www.ibiblio.org/apollo/yaAGC.html) simulator come from
[Virtual AGC](https://github.com/virtualagc/virtualagc). A script builds them from a pinned
commit, with the patches in `scripts/yaagc-patches` that the tests need (it needs curl, make and
a C compiler). Rerun it when the pin or the patches change.

```bash
scripts/install-agc-tools.sh       # yaYUL and yaAGC into .agc-tools/bin
cargo build

cargo run -- run examples/units.moon                  # compile, assemble, run: ASSRTVAL = 105
cargo run -- build examples/units.moon -o units.agc   # the assembly
cargo run -- build examples/p66.moon --rope p66.bin   # the rope, for yaAGC or NASSP
cargo run -- report examples/ranged_types.moon        # the build report
cargo run -- report examples/p66.moon --test examples/p66.test.moon   # the test build
```

`cargo run -- help` lists the rest: `--dump=hir|mir|lir`, `scenario` (a NASSP scenario that
flies the rope), and the test options.

## Testing

```bash
cargo fmt --check && cargo clippy --all-targets -- -D warnings
cargo test                          # the default suite
MOONSHOT_SWEEP=full cargo test      # and every restart program GOJAMed at every instruction
```

`cargo test` compiles every program in `tests/programs/` and `examples/`, runs it on yaAGC and
checks what its header expects: values, alarms, compile errors against a snapshot, the DSKY, the
output channels, the world model. Every run also checks measured time against the compiler's
bounds. Each restart program is swept: run again and again with a GOJAM forced at a sample of
its instructions, and by `MOONSHOT_SWEEP=full` at every one, it must still get the right answer.
The runtime, the scheduler, the yaAGC patches and the arithmetic model have tests of their own,
and a differential test checks the compiler's arithmetic against the Rust model on random
programs. [docs/testing.md](docs/testing.md) has the headers, the sweeps and the other settings.

CI runs fmt, clippy and the default suite on Ubuntu and macOS, and the full sweep on Ubuntu.

## Layout

- `crates/syntax`: lexer, grammar (LALRPOP), spans and diagnostics.
- `crates/compiler`: HIR, MIR and LIR, the analyses, layout and the yaYUL emitter; the stdlib
  (`crates/compiler/src/stdlib`) and the build report.
- `crates/agc`: the instruction set, its costs and a model of the AGC's arithmetic.
- `crates/harness`: runs ropes on yaAGC: test headers, the debugger, restart sweeps, the world
  model.
- `crates/moonshot`: the `moonshot` command, and the program, example, sweep and differential
  tests.
- `runtime/`: the AGC runtime, from Luminary099 (`runtime/luminary`, `runtime/pinball`) and
  adapted (`runtime/adapted`, `runtime/sched`); `runtime/interface.moon` declares what the
  compiler may call.
- `tests/programs/`, `tests/runtime/`: program tests and hand-written runtime tests.
- `scripts/`: the AGC tools' install, their pin and patches, and the timing coverage report.

## Docs

- [semantics.md](docs/semantics.md): the language: what a program means and what the compiler
  proves.
- [architecture.md](docs/architecture.md): how the toolchain is built: crates, pipeline, IRs,
  analyses, backend, harness.
- [ir.md](docs/ir.md): the three IRs, HIR, MIR and LIR.
- [runtime.md](docs/runtime.md): the runtime, what it took from Luminary and what it changed, and
  its interface.
- [diagnostics.md](docs/diagnostics.md): error and warning codes.
- [testing.md](docs/testing.md): the tests, their headers, restart sweeps.
- [implementation-plan.md](docs/implementation-plan.md): the phases and checkpoints, and where
  each stands.
- [luminary-notes.md](docs/luminary-notes.md): facts about Luminary the design relies on, with
  sources.
- [nassp.md](docs/nassp.md): what flying in NASSP takes, and the gaps.
- [proposals/](docs/proposals): the design proposals for each feature, with their review
  history.

## Links

- [The Virtual AGC Project](https://www.ibiblio.org/apollo/index.html)
- [NASSP](https://github.com/orbiternassp/NASSP), Project Apollo for Orbiter
- [Video log](https://youtu.be/VHDkWppysQI) of the development of another compiler targeting the
  AGC

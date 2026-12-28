# Moonshot Language + Toolchain

A language and compiler toolchain targeting the Apollo Guidance Computer. This is a hobby
project started to learn more about the AGC architecture and software.

## Current Status

 * ✅ Basic language parsing, compilation, and code generation
 * ✅ Basic function calls working
 * ✅ Integration tests that run every test program on `yaAGC`
 * ❌ Most program validation
 * ❌ Type validation between i15s and fixed point values
 * ❌ Major language features (loops, if statements, binary arithmetic)
 * ❌ Most standard library functions
 * ❌ Runtime support for states and program dispatch

## Example

This is an early sketch of where the language is headed. `inc` and `prog` have since been removed
(modules with `use` will replace them; see [docs/architecture.md](docs/architecture.md)), and so
have a state's `[values]` header and `yield`: a state is its parameters, and a wait is part of a
`goto` ([docs/proposals/restart-model.md](docs/proposals/restart-model.md)). The `dsky`, `mem` and
`timer` libraries aren't implemented yet.
[examples/](examples/README.md) has programs that compile and run today, one per feature.
[docs/semantics.md](docs/semantics.md) is the draft design for the language's semantics.

```
// main.mns
inc "progs/write_mem.mns" as write_mem
inc "progs/test_multistate.mns" as test_multistate

prog {
    .verb = 99;
    .noun = 98;
    .entry = write_mem::main;
}

prog {
    .verb = 10;
    .noun = 97;
    .entry = test_multistate::main;
}

// progs/write_mem.mns
state main () [
    addr: i15 = 0;
    value: i15 = 0;
] {
    addr = $dsky::read_value();
    value = $dsky::read_value();
    $mem::write(addr: addr, value: value);
}

// progs/test_multistate.mns
state main () {
    goto other_state(count: 0);
}

state other_state (count: i15) [
    count: i15 = count;
] {
    $dsky::write_value(register: 0, value: count);
    yield $timer::wait(duration: 10);
    goto other_state(count: calculate_next(current: count));
}

sub calculate_next (current: i15) -> i15 {
    return current + 1;
}

```

## Getting Started

The compiler is written in Rust. It builds with 1.85 or newer, but `rust-toolchain.toml` pins the
release CI uses (rustup installs it), so clippy says the same here and there.

The compiler compiles a program to AGC assembly, which the [yaYUL](https://www.ibiblio.org/apollo/yaYUL.html) assembler turns into a 'rope' that
[yaAGC](https://www.ibiblio.org/apollo/yaAGC.html) runs. Both come from the
[Virtual AGC](https://github.com/virtualagc/virtualagc) project; a script builds them from a
pinned commit (needs curl, make and a C compiler):

```bash
scripts/install-agc-tools.sh       # builds yaYUL and yaAGC into .agc-tools/bin
cargo build

cargo run -- run examples/units.moon                # compile, assemble, run: ASSRTVAL = 105
cargo run -- build examples/units.moon -o units.agc  # just the assembly
```

## Testing

```bash
cargo test
```

This compiles every program in `tests/programs`, runs it on yaAGC and checks the values it
leaves behind, plus the compile errors it should produce. See [docs/testing.md](docs/testing.md).

## Helpful Links
 * [The Virtual AGC Project](https://www.ibiblio.org/apollo/index.html) homepage
 * [Video log](https://youtu.be/VHDkWppysQI) of the development of another compiler targeting
   the AGC

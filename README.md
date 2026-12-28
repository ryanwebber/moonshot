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

A small descent-engine burn, from [examples/states.moon](examples/states.moon): a program is
states the job moves between, a state is its parameters (what a restart keeps), and a wait is a
state of its own. [examples/](examples/README.md) has one tested program per feature.
[docs/semantics.md](docs/semantics.md) is the design for the language's semantics.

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

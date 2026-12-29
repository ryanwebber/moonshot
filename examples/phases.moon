// expect: ASSRTVAL = 9
//
// Phases: a procedure in stages, as one state with a phase parameter.
//
// A procedure with several stages can be several states, or one state whose parameters say how
// far it has got: here an `enum`, matched at the top of the body. `match` must be exhaustive, so
// the compiler checks every phase is handled. It's the shape of Luminary's own restart tables,
// where a job's progress was a phase number in its restart group: a restart runs the phase the job
// was in again, and each `goto` moves it on, saving the next phase and what it needs at once.
// `goto descent_burn(phase: …, ..)` gives the phase and keeps the other parameters as they are.
//
// This one is a descent burn: ullage, then ignition, three trimmed half-seconds of thrust, and
// shutdown, reporting the impulse delivered.

enum Phase { Ullage, Ignite, Thrust, Shutdown }

// Discretes: a stand-in for the engine and ullage channels, which aren't built yet. Setting a
// discrete is an absolute write, so `repeatable`: a restart that sets it again does no harm.
sub set_ullage(on: bool) {
    var bit: int = 0;
    if on {
        bit = 1;
    }
    @asm(effect: repeatable) CA (bit);
}

sub set_engine(on: bool) {
    var bit: int = 0;
    if on {
        bit = 1;
    }
    @asm(effect: repeatable) CA (bit);
}

// A trim pulse is incremental, so `once`, and its plain `@asm` takes `commit`.
sub fire_trim(pulses: int) once {
    var n: int = pulses;
    commit {
        @asm CA (n);
        @asm TS (n);
    }
}

sub trim_pulses(left: int) -> int {
    return left + 1;
}

state main () {
    goto descent_burn(phase: Phase::Ullage, left: 3, lit: $clock::now(), impulse: 0);
}

state descent_burn (phase: Phase, left: int, lit: time, impulse: int) {
    match phase {
        Phase::Ullage => {
            set_ullage(on: true);
            goto wait(for: 4cs) then goto descent_burn(phase: Phase::Ignite, ..);
        }
        Phase::Ignite => {
            set_engine(on: true);
            set_ullage(on: false);
            goto descent_burn(phase: Phase::Thrust, lit: $clock::now(), ..);
        }
        Phase::Thrust => {
            if left <= 0 {
                goto descent_burn(phase: Phase::Shutdown, ..);
            }
            // Everything that can fail comes before the trim fires (restart_safety.moon). `left - 1`
            // can come after it: `left` is at least 1 here, so range analysis proves it can't overflow.
            // The wait's deadline can't fail either.
            let pulses = trim_pulses(left: left);
            let next_left = left - 1;
            let next_impulse = impulse + 3;
            commit fire_trim(pulses: pulses);
            goto wait(for: 2cs) then goto descent_burn(
                phase: Phase::Thrust,
                left: next_left,
                impulse: next_impulse,
                ..
            );
        }
        Phase::Shutdown => {
            set_engine(on: false);
            $tests::exit_with(value: impulse);
            done;
        }
    }
}

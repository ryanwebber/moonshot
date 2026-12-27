// expect: ASSRTVAL = 12
//
// States: a program is states the job moves between, each with values it keeps.
//
// A state's parameters are what a `goto` passes it, and only its initialisers (the `[...]` after
// them) read them: they make the state's values, which its body reads and writes. `goto` is a
// checkpoint: the arguments are worked out in the old state and committed with it, so a restart
// enters the new state afresh, never half way between. `done` ends the job.
//
// `yield` is a checkpoint inside a state: the job gives way and, with `after` or `at`, sleeps.
// What the state needs after it is committed first, so a restart goes on from the yield, not from
// the top. A local the body still needs after a yield (`delivered` below) is kept that way too:
// the compiler makes it one of the state's values. `$clock::now()` reads the mission clock, as a
// `time`, and a `time` plus a duration is a time.
//
// This one is a small descent-engine burn: settle the propellant, burn in steps of half a second,
// then shut down and report the impulse delivered.

state main () [] {
    goto ullage(steps: 4);
}

// The ullage jets settle the propellant for a second before the engine lights.
state ullage (steps: int) [steps] {
    let lit: time = $clock::now() + 1s;
    yield at lit;
    goto burn(steps: steps, lit: lit);
}

// Each half-second step delivers 3 units of impulse. `left` and `delivered` survive every yield.
state burn (steps: int, lit: time) [left: int = steps, lit] {
    var delivered: int = 0;
    while left > 0 bound 10 {
        delivered = delivered + 3;
        left = left - 1;
        yield after 50cs;
    }
    // Four steps of half a second: two seconds after the engine lit, give or take a little.
    let burned = $clock::now() - lit;
    if burned < 2s or burned > 210cs {
        alarm(0o1);
    }
    goto shutdown(impulse: delivered);
}

state shutdown (impulse: int) [impulse] {
    $tests::exit_with(value: impulse);
    done;
}

// expect: ASSRTVAL = 12
//
// States: a program is states the job moves between, and a state is its parameters.
//
// A restart runs the state the job is in again, from the top, with the arguments it was given.
// So what a state keeps is exactly its parameter list: its body reads them but can't assign
// them, and its locals (`let`, `var`) are scratch, made again on each run. The only way to move
// on is `goto` (or `done`, which ends the job). A `goto` works its arguments out in the old
// state, then saves the new state and its arguments all at once: a restart sees the old state or
// the new one, never a mix.
//
// Waiting is a state too. `goto wait(for: d) then goto S(…);` enters `S` once `d` has passed,
// and `goto wait_until(time: t) then goto S(…);` at the mission time `t`. `wait` saves its
// due time, now plus `d`, so a restart while the job waits waits only for what's left, and a
// restart after it woke doesn't wait again. Repeating is a `goto` to the same state, and `goto S(a: x, ..)` changes
// some parameters and keeps the rest.
// `$clock::now()` reads the mission clock, as a `time`, and a `time` plus a duration is a time.
//
// This one is a small descent-engine burn: settle the propellant, burn in steps of half a second,
// then shut down and report the impulse delivered.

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

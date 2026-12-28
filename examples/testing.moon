// Testing: a program test ends in a state that says how it went.
//
// `goto $tests::pass;` ends the program as passed, and `goto $tests::fail(code: n);` ends it
// failed, with `n`, a constant from 1 to 16383, in the run's output: `moonshot run` prints
// "ended in `goto $tests::fail(code: n)`" and fails, and so does the program's test, whatever
// its header says. Give each fail its own code, so the output says which check failed. A test
// with no `// expect:` lines must end in `$tests::pass`; one with them may end in `done` too,
// and its lines check the values the program left (`$tests::exit_with(value: v)` sets
// ASSRTVAL, `$tests::set_raw(slot: s, value: v)` the test word TESTWs).
//
// `goto S;`, with no parentheses, is `goto S()`, for any state with no parameters.
//
// This one checks a short countdown: each step waits 10 cs, and must wake on time, and the
// countdown must end at zero after four steps.

state main () {
    goto countdown(left: 4, steps: 0, due: $clock::now() + 10cs);
}

state countdown (left: int, steps: int, due: time) {
    if left == 0 {
        if steps != 4 {
            goto $tests::fail(code: 1);
        }
        goto $tests::pass;
    }
    goto wait_until(time: due) then goto tick(left: left, steps: steps, due: due);
}

state tick (left: int, steps: int, due: time) {
    let now = $clock::now();
    if now < due or now > due + 1cs {
        goto $tests::fail(code: 2);
    }
    goto countdown(left: left - 1, steps: steps + 1, due: due + 10cs);
}

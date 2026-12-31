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
// This one checks a short countdown: each step waits 10 cs, and must wake on time, 10 to 12 cs
// after it went to sleep, and the countdown must end at zero after four steps.

state main () {
    goto countdown(left: 4, steps: 0);
}

state countdown (left: int, steps: int) {
    if left == 0 {
        if steps != 4 {
            goto $tests::fail(code: 1);
        }
        goto $tests::pass;
    }
    let slept = $clock::now();
    goto wait(for: 10cs) then goto tick(left: left, steps: steps, slept: slept);
}

state tick (left: int, steps: int, slept: time) {
    let now = $clock::now();
    if now < slept + 10cs or now > slept + 12cs {
        goto $tests::fail(code: 2);
    }
    goto countdown(left: left - 1, steps: steps + 1);
}

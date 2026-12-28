// A `requires` that is false whatever the arguments is a warning: every `goto` into the state
// takes its `else`.
// expect: TESTW0 = 2
state main () {
    goto never(n: 1) else {
        goto fallback(n: 2);
    }
}

state never (n: int) requires { n > 0 and false } {
    $tests::set_raw(slot: 0, value: n);
    done;
}

state fallback (n: int) {
    $tests::set_raw(slot: 0, value: n);
    done;
}

// A state's parameters keep their words through its body and its save: `step` works out its
// temporaries from `n`, and a GOJAM after that, before the save is under way, runs `step` again
// from the `n` it was given, which none of them took.
// expect: TESTW0 = 12
// restart-at: step.body, hit 1
// restart-at: finish.save, hit 1, after 2 cycles
state main () {
    goto step(n: 5);
}

state step (n: int) {
    let doubled: int = n + n;
    goto finish(m: doubled + 2);
}

state finish (m: int) {
    $tests::set_raw(slot: 0, value: m);
    done;
}

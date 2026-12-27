// A `yield` is a checkpoint too: a `once` call may go just before it, and a restart after the
// call comes back to the `yield`, not to the state's entry.
// expect: TESTW0 = 3
// expect: TESTW1 = 1
state main () [fired: int = 0] {
    for i in 1..3 {
        fired = fired + 1;
        pulse();
        yield;
    }
    $tests::set_raw(slot: 0, value: fired);
    let start: time = $clock::now();
    let until = start + 1s;
    pulse();
    yield at until;
    $tests::set_raw(slot: 1, value: 1);
    done;
}

sub pulse() {
    var x: int = 1;
    @asm CA (x);
}

// A `goto` that waits is a checkpoint like any other: a `once` call may go just before it, and a
// restart after the call runs the state again from the top only until the goto saves.
// expect: TESTW0 = 3
// expect: TESTW1 = 1
state main () {
    goto fire(fired: 0);
}

state fire (fired: int) {
    if fired == 3 {
        $tests::set_raw(slot: 0, value: fired);
        let wake = $clock::now() + 1s;
        pulse();
        goto last() at wake;
    }
    let next = fired + 1;
    pulse();
    goto fire(fired: next) after 2cs;
}

state last () {
    $tests::set_raw(slot: 1, value: 1);
    done;
}

sub pulse() {
    var x: int = 1;
    @asm CA (x);
}

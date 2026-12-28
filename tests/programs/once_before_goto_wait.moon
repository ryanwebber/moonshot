// A `goto` that waits is a save like any other: a committed action may go just before it, and a
// restart after the action runs the state again from the top only until the goto saves.
// `after d` can't fail, and nor can a wake time worked out before the `commit`.
// expect: TESTW0 = 3
// expect: TESTW1 = 1
state main () {
    goto fire(fired: 0);
}

state fire (fired: int) {
    if fired == 3 {
        $tests::set_raw(slot: 0, value: fired);
        let wake = $clock::now() + 1s;
        commit pulse();
        goto last() at wake;
    }
    let next = fired + 1;
    commit pulse();
    goto fire(fired: next) after 2cs;
}

state last () {
    $tests::set_raw(slot: 1, value: 1);
    done;
}

sub pulse() once {
    var x: int = 1;
    commit {
        @asm CA (x);
    }
}

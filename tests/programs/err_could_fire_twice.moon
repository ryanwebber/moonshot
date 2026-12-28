// From a committed action to the state's `goto` or `done`, nothing may fail: a restart would run
// the state again from the top and repeat the action. That covers the `goto`'s arguments (a wait's
// time too), later statements in the same `commit` block, and what a `once` sub does after its own
// action.
// expect-error: error[E0412]: `pulse` could fire twice
// expect-error: error[E0412]: `pulse` could fire twice
// expect-error: error[E0412]: `pulse` could fire twice
// expect-error: error[E0412]: `pulse` could fire twice
// expect-error: error[E0412]: `pulse` could fire twice
// expect-error: error[E0412]: `pulse` could fire twice
state main () {
    var n: int = 1;
    commit pulse();
    goto next(n: n + 1);                // the sum is checked
}

state next (n: int) {
    commit {
        pulse();
        check(n < 5, alarm: 0o4001);    // a later statement in the block
    }
    commit pulse();
    let m = risky(n: n);                // a call to a sub that can fail
    goto timed(start: $clock::now());
}

state timed (start: time) {
    commit pulse();
    goto wait_until(time: start + 1s) then goto loop(n: 3);    // the wait's time can overflow
}

state loop (n: int) {
    var i: int = 0;
    commit pulse();
    while i < n bound 2 {               // the bound can run out
        i = wrap(i + 1);
    }
    goto last(n: i);
}

state last (n: int) {
    let a = commit counted(n: n);
    done;
}

sub pulse() once {
    var x: int = 0;
    commit {
        @asm CA (x);
        @asm TS (x);
    }
}

sub risky(n: int) -> int {
    return n + 3;
}

// In a `once` sub, the stretch after its action runs to its `return`.
sub counted(n: int) once -> int {
    commit pulse();
    return n + 1;
}

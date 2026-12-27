// After a `yield`, a restart comes back to the `yield`: the diagnostic points there, not at the
// state's entry. The `yield at`'s time is worked out after the call, and can fail.
// expect-error: error[E0402]: a `once` call must be followed at once by a checkpoint
// expect-error: error[E0402]: a `once` call must be followed at once by a checkpoint
state main () [] {
    var n: int = 1;
    yield;
    n = n + 1;
    let start: time = $clock::now();
    pulse();
    yield at start + 1s;
    $tests::exit_with(value: n);
    done;
}

sub pulse() {
    var x: int = 1;
    @asm CA (x);
}

// Where paths from the entry and from a `yield` meet before the call, a restart goes back to
// whichever the job last passed: the diagnostic names both.
state either (n: int) [n] {
    if n > 0 {
        yield;
    }
    pulse();
    $tests::exit_with(value: n + 1);
    done;
}

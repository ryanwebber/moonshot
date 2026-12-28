// What the once rule accepts. A committed action (a call to a `once` sub, or a plain `@asm`) may
// be followed, until the state's `goto` or `done`, by anything that can't fail: moves,
// comparisons, branches, arithmetic range analysis proves safe, and calls to subs that can't fail.
// expect: TESTW0 = 42
// expect: TESTW1 = 62
// expect: TESTW2 = 1
// expect: TESTW3 = 2
// expect: TESTW4 = 7

type Small = int in 0..10;
state main () {
    var n: int = 20;
    // `commit f(…)` is an expression: its value is the call's.
    let a = commit twice(n: 21);
    $tests::set_raw(slot: 0, value: a);
    let b = wrap(a + n);
    $tests::set_raw(slot: 1, value: b);
    if a > 40 {
        $tests::set_raw(slot: 2, value: 1);
        let small: Small = 7;
        commit {
            pulse_twice(n: small);
            $tests::set_raw(slot: 4, value: small);
        }
        // `small + 1` can't overflow, so it may come after the action.
        goto next(n: wrap(b - 60), m: small + 1);
    }
    done;
}

state next (n: int, m: int) {
    $tests::set_raw(slot: 3, value: n);
    done;
}

// A sub that commits is `once`, and its own action takes `commit` too. What follows the action
// in the sub can't fail either: here it returns what it made.
sub twice(n: int) once -> int {
    let x = commit pulse(n: n);
    return x;
}

sub pulse(n: int) once -> int {
    var x: int = n;
    commit {
        @asm CA (x);
        @asm AD (x);
        @asm TS (x);
    }
    return x;
}

// A `commit` block may hold any statements, and several actions.
sub pulse_twice(n: Small) once {
    commit {
        pulse(n: n);
        if n > 5 {
            pulse(n: n);
        }
    }
}

// A plain `goto` needs no `else` when an `if` around it tests the state's `requires` on the same
// arguments, and nothing it reads changes in between: here a sub call the compiler can't see
// into, and a self-`goto` that counts down.
// expect: TESTW0 = 3
// expect: TESTW1 = 2
sub positive(x: int) -> bool {
    return x > 0;
}

state main () {
    var a: int = 4;
    if positive(x: a) {
        goto count(n: a, steps: 0);
    }
    done;
}

state count (n: int, steps: int) requires { positive(x: n) } {
    if positive(x: n - 2) {
        goto count(n: n - 2, steps: steps + 1);
    }
    $tests::set_raw(slot: 0, value: steps + 2);
    // `not` and an `else` work too.
    if not positive(x: steps) {
        done;
    } else {
        goto report(steps: steps);
    }
}

state report (steps: int) requires { positive(x: steps) } {
    $tests::set_raw(slot: 1, value: steps + 1);
    done;
}

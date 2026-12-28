// An `else` that can't run is a warning: when range analysis proves the `requires` from the
// arguments, and when an `if` around the `goto` tests it already.
// expect: TESTW0 = 3
sub positive(x: int) -> bool {
    return x > 0;
}

state main () {
    goto step(n: 1) else {
        done;
    }
}

state step (n: int) requires { n > 0 } {
    if positive(x: n + 1) {
        goto last(n: n + 1) else {
            done;
        }
    }
    done;
}

state last (n: int) requires { positive(x: n) } {
    $tests::set_raw(slot: 0, value: n + 1);
    done;
}

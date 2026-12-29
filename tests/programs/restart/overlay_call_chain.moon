// The workspaces of subs on one call chain stack: `first` holds `a` across its call to
// `second`, which calls `third`, and neither callee's temporaries take `a`'s words. A GOJAM inside
// the chain runs `main` again from the top.
// expect: ASSRTVAL = 10
// restart-at: main.entry, hit 1, after 20 cycles
// restart-at: main.entry, hit 1, after 40 cycles
// restart-at: main.entry, hit 1, after 60 cycles
state main () {
    let x: int = first(n: 1);
    $tests::exit_with(value: x);
    done;
}

sub first(n: int) -> int {
    let a: int = n + n + n + n + n;
    let m: int = second(n: n + 1);
    return m + a;
}

sub second(n: int) -> int {
    let b: int = n + n;
    return third(n: n) + b - n;
}

sub third(n: int) -> int {
    let c: int = n + 1;
    return c;
}

// expect: ASSRTVAL = 6
state main () [] {
    let x: int = first(n: 1);
    $tests::exit_with(value: x);
    done;
}

sub first(n: int) -> int {
    let m: int = second(n: n + 1);
    return m + 1;
}

sub second(n: int) -> int {
    return third(n: n) + n;
}

sub third(n: int) -> int {
    return n + 1;
}

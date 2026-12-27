state main () [] {
    let c: int = 2;
    let q: int = add(a: 1, b: c);
    $tests::exit_with(value: q);
    done;
}

sub add(a: int, b: int) -> int {
    return a + b;
}

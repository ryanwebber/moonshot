// `while` stops when its condition is false; its `else` runs only when the bound runs out.
// expect: ASSRTVAL = 1000
state main () [] {
    var n: int = 0;
    while n < 5 bound 10 {
        n = n + 1;
    } else {
        $tests::exit_with(value: 1);
    }
    expect(got: n, want: 5, id: 2);
    // The bound is how many times the body may run: exactly 5 is enough.
    n = 0;
    while n < 5 bound 5 {
        n = n + 1;
    } else {
        $tests::exit_with(value: 3);
    }
    expect(got: n, want: 5, id: 4);
    // One short, and the `else` runs instead of a sixth pass.
    n = 0;
    var ran_out: bool = false;
    while n < 5 bound 4 {
        n = n + 1;
    } else {
        ran_out = true;
    }
    expect(got: n, want: 4, id: 5);
    if not ran_out {
        $tests::exit_with(value: 6);
    }
    // A condition false at the start runs nothing.
    while n > 100 bound 3 {
        $tests::exit_with(value: 7);
    }
    $tests::exit_with(value: 1000);
    done;
}

sub expect(got: int, want: int, id: int) {
    if got != want {
        $tests::exit_with(value: id);
    }
}

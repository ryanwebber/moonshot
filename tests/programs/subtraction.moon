// `-` and unary minus, with variables and constants on either side.
// expect: ASSRTVAL = 1000
state main () [] {
    let a: int = 10;
    let b: int = 3;
    expect(got: a - b, want: 7, id: 1);
    expect(got: b - a, want: -7, id: 2);
    expect(got: a - 3, want: 7, id: 3);
    expect(got: 3 - a, want: -7, id: 4);
    expect(got: -a, want: -10, id: 5);
    expect(got: -(-a), want: 10, id: 6);
    expect(got: -a + b, want: -7, id: 7);
    expect(got: a - 0, want: 10, id: 8);
    expect(got: 0 - a, want: -10, id: 9);
    var c: int = a;
    c = c - b;
    c = b - c;
    expect(got: c, want: -4, id: 10);
    c = -c;
    expect(got: c, want: 4, id: 11);
    expect(got: -16383 - 0, want: -16383, id: 12);
    $tests::exit_with(value: 1000);
    done;
}

sub expect(got: int, want: int, id: int) {
    if got != want {
        $tests::exit_with(value: id);
    }
}

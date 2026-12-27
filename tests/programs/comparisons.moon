// Every comparison on pairs whose difference doesn't fit in a word, on minus zero (equal to
// plus zero), and against constants on either side. `bits` sets 1, 2, 4, 8, 16 and 32 for `<`,
// `<=`, `>`, `>=`, `==` and `!=`: 35 is "less", 44 "greater" and 26 "equal".
// expect: ASSRTVAL = 1000
state main () [] {
    let zero: int = 0;
    let minus_zero: int = -zero;
    let big: int = 16383;
    let small: int = -16383;
    expect(got: bits(a: 2, b: 3), want: 35, id: 1);
    expect(got: bits(a: 3, b: 2), want: 44, id: 2);
    expect(got: bits(a: 2, b: 2), want: 26, id: 3);
    expect(got: bits(a: big, b: small), want: 44, id: 4);
    expect(got: bits(a: small, b: big), want: 35, id: 5);
    expect(got: bits(a: small, b: small), want: 26, id: 6);
    expect(got: bits(a: zero, b: minus_zero), want: 26, id: 7);
    expect(got: bits(a: minus_zero, b: zero), want: 26, id: 8);
    expect(got: bits(a: -1, b: minus_zero), want: 35, id: 9);
    expect(got: bits(a: minus_zero, b: -1), want: 44, id: 10);
    expect(got: against_big(a: small), want: 35, id: 11);
    expect(got: against_big(a: big), want: 26, id: 12);
    expect(got: small_against(b: big), want: 35, id: 13);
    expect(got: small_against(b: small), want: 26, id: 14);
    expect(got: against_zero(a: minus_zero), want: 26, id: 15);
    expect(got: against_zero(a: -5), want: 35, id: 16);
    $tests::exit_with(value: 1000);
    done;
}

sub expect(got: int, want: int, id: int) {
    if got != want {
        $tests::exit_with(value: id);
    }
}

sub bits(a: int, b: int) -> int {
    var n: int = 0;
    if a < b { n = n + 1; }
    if a <= b { n = n + 2; }
    if a > b { n = n + 4; }
    if a >= b { n = n + 8; }
    if a == b { n = n + 16; }
    if a != b { n = n + 32; }
    return n;
}

sub against_big(a: int) -> int {
    var n: int = 0;
    if a < 16383 { n = n + 1; }
    if a <= 16383 { n = n + 2; }
    if a > 16383 { n = n + 4; }
    if a >= 16383 { n = n + 8; }
    if a == 16383 { n = n + 16; }
    if a != 16383 { n = n + 32; }
    return n;
}

sub small_against(b: int) -> int {
    var n: int = 0;
    if -16383 < b { n = n + 1; }
    if -16383 <= b { n = n + 2; }
    if -16383 > b { n = n + 4; }
    if -16383 >= b { n = n + 8; }
    if -16383 == b { n = n + 16; }
    if -16383 != b { n = n + 32; }
    return n;
}

sub against_zero(a: int) -> int {
    var n: int = 0;
    if a < 0 { n = n + 1; }
    if a <= 0 { n = n + 2; }
    if a > 0 { n = n + 4; }
    if a >= 0 { n = n + 8; }
    if a == 0 { n = n + 16; }
    if a != 0 { n = n + 32; }
    return n;
}

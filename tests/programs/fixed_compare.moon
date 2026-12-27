// Comparisons of dps by upper words and then lower ones, and of sps at different scales. `bits`
// sets 1, 2, 4, 8, 16 and 32 for `<`, `<=`, `>`, `>=`, `==` and `!=`: 35 is "less", 44
// "greater" and 26 "equal". The dp<B7> literals are (560, 6913), (560, 6912), (559, 6913),
// (561, 0) and (560, 16383).
// expect: ASSRTVAL = 1000
state main () [] {
    let d: dp<B7> = 4.378296375274658203125;
    let lower_lo: dp<B7> = 4.3782958984375;
    let lower_hi: dp<B7> = 4.370483875274658203125;
    let carry: dp<B7> = 4.3828125;
    let below_carry: dp<B7> = 4.382812023162841796875;
    let zero: dp<B7> = d - d;
    expect(got: bits(a: d, b: lower_lo), want: 44, id: 1);
    expect(got: bits(a: lower_lo, b: d), want: 35, id: 2);
    expect(got: bits(a: d, b: lower_hi), want: 44, id: 3);
    expect(got: bits(a: lower_hi, b: d), want: 35, id: 4);
    expect(got: bits(a: d, b: d), want: 26, id: 5);
    expect(got: bits(a: carry, b: below_carry), want: 44, id: 6);
    expect(got: bits(a: -carry, b: -below_carry), want: 35, id: 7);
    expect(got: bits(a: -d, b: -lower_lo), want: 35, id: 8);
    expect(got: bits(a: zero, b: -zero), want: 26, id: 9);
    expect(got: bits(a: -lower_lo, b: zero), want: 35, id: 10);
    expect(got: against_d(a: d), want: 26, id: 11);
    expect(got: against_d(a: lower_lo), want: 35, id: 12);
    // An sp<B2> and an sp<B5> compare at B5.
    let x: sp<B2> = 1.5;
    let y: sp<B5> = 1.5;
    let z: sp<B5> = 1.75;
    expect(got: sp_bits(a: x, b: y), want: 26, id: 13);
    expect(got: sp_bits(a: x, b: z), want: 35, id: 14);
    expect(got: sp_bits(a: -x, b: -z), want: 44, id: 15);
    $tests::exit_with(value: 1000);
    done;
}

sub expect(got: int, want: int, id: int) {
    if got != want {
        $tests::exit_with(value: id);
    }
}

sub bits(a: dp<B7>, b: dp<B7>) -> int {
    var n: int = 0;
    if a < b { n = n + 1; }
    if a <= b { n = n + 2; }
    if a > b { n = n + 4; }
    if a >= b { n = n + 8; }
    if a == b { n = n + 16; }
    if a != b { n = n + 32; }
    return n;
}

sub against_d(a: dp<B7>) -> int {
    var n: int = 0;
    if a < 4.378296375274658203125 { n = n + 1; }
    if a <= 4.378296375274658203125 { n = n + 2; }
    if a > 4.378296375274658203125 { n = n + 4; }
    if a >= 4.378296375274658203125 { n = n + 8; }
    if a == 4.378296375274658203125 { n = n + 16; }
    if a != 4.378296375274658203125 { n = n + 32; }
    return n;
}

sub sp_bits(a: sp<B2>, b: sp<B5>) -> int {
    var n: int = 0;
    if a < b { n = n + 1; }
    if a <= b { n = n + 2; }
    if a > b { n = n + 4; }
    if a >= b { n = n + 8; }
    if a == b { n = n + 16; }
    if a != b { n = n + 32; }
    return n;
}

// A quotient by an `sp` that goes into a `dp` is a `dp`: the exact quotient truncated toward zero,
// at the `dp`'s scale, so a small one keeps its bits. Straight into dp<B28>, whose last bit is 1,
// 73 / 0.5 is 146; an `sp` at B28 would have lost it (its last bit is 2^14). Each sub divides
// values it can't see, so the guards are in the code; main divides ones range analysis knows.
// Each wrong quotient raises its own alarm; the run ends with the first.
// expect: ASSRTVAL = 146
sub coarse(x: sp<B7>, y: sp<B0>) -> dp<B28> {
    return x / y;
}

// 1 + 2^-12 over 2^-6 is 64 + 2^-6 at B20, whose last bit is 2^-8: the quotient needs the
// dividend's bits below the two words a `DV` divides.
sub fine(d: dp<B7>, g: sp<B0>) -> dp<B20> {
    return d / g;
}

sub too_large(x: sp<B0>, y: sp<B0>) -> dp<B4> {
    return saturate(x / y);
}

state main () {
    let q = coarse(x: 73.0, y: 0.5);
    if q != 146 {
        alarm(0o1);
    }
    if coarse(x: -73.0, y: 0.5) != -146 {
        alarm(0o2);
    }
    if coarse(x: 73.0, y: -0.5) != -146 {
        alarm(0o3);
    }
    // Truncated toward zero: 73 / 0.75 is 97.33.
    if coarse(x: -73.0, y: 0.75) != -97 {
        alarm(0o4);
    }
    if fine(d: 1.000244140625, g: 0.015625) != 64.015625 {
        alarm(0o5);
    }
    if fine(d: -1.000244140625, g: 0.015625) != -64.015625 {
        alarm(0o6);
    }
    // 0.375 / 2^-10 is 384: every dividend bit is below the upper word at B28.
    let x: sp<B0> = 0.375;
    let y: sp<B0> = 0.0009765625;
    let big: dp<B28> = x / y;
    if big != 384 {
        alarm(0o7);
    }
    // 384 doesn't fit B4, and by zero is the largest with the dividend's sign.
    let most: dp<B4> = 15.999999940395355224609375;
    if too_large(x: 0.375, y: 0.0009765625) != most {
        alarm(0o10);
    }
    if too_large(x: -0.375, y: 0.0) != -most {
        alarm(0o11);
    }
    $tests::exit_with(value: q as int);
    done;
}

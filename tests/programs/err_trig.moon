// `sin` and `cos` take an angle as an `sp<B-1, rev>`: a number without the unit, another scale or
// a vector is an error, and `as` converts it.
// expect-error: error[E0110]: `sin` takes an `sp<B-1, rev>`
// expect-error: error[E0110]: `cos` takes an `sp<B-1, rev>`
// expect-error: error[E0110]: `sin` takes an `sp<B-1, rev>`
state main () {
    let turns: sp<B-1> = 0.25;
    let wide: sp<B0, rev> = 0.75rev;
    let v: vec<sp<B-1, rev>> = [0.125rev, 0.0rev, 0.0rev];
    let a = sin(turns);
    let b = cos(wide);
    let c = sin(v);
    done;
}

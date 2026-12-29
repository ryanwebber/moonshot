// A module-level `var`'s first value has the errors a `const`'s and a `let`'s of the same type
// and value have: inexact literals, narrowing, ranges and units, in a part of a value too.
// expect-error: error[E0209]: `0.1` isn't exact as an `sp<B1>`: the nearest values are 0.0999755859375 and 0.10009765625
// expect-error: error[E0209]: `0.1` isn't exact as an `sp<B1>`: the nearest values are 0.0999755859375 and 0.10009765625
// expect-error: error[E0112]: `dp<B9, m>` doesn't implicitly convert to `sp<B9, m>`
// expect-error: error[E0112]: `dp<B9, m>` doesn't implicitly convert to `sp<B9, m>`
// expect-error: error[E0208]: `120.0m/s` is outside `sp<B9, m/s> in -100..100`
// expect-error: error[E0208]: `120.0m/s` is outside `sp<B9, m/s> in -100..100`
// expect-error: error[E0118]: `2.0s` is in `s`, but `C4` is declared in `m`
// expect-error: error[E0118]: `2.0s` is in `s`, but `v4` is declared in `m`
// expect-error: error[E0112]: `vec<dp<B9, m>>` doesn't implicitly convert to `vec<sp<B9, m>>`
// expect-error: error[E0118]: `2.0s` is in `s`, but the value of `Option<sp<B9, m>>` is in `m`
// expect-error: error[E0209]: `0.1` isn't exact as an `sp<B1>`: the nearest values are 0.0999755859375 and 0.10009765625
// expect-error: error[E0112]: `dp<B9, m>` doesn't implicitly convert to `sp<B9, m>`
// expect-error: error[E0208]: `120.0m/s` is outside `sp<B9, m/s> in -100..100`
// expect-error: error[E0118]: `2.0s` is in `s`, but `l4` is declared in `m`
// expect-error: error[E0112]: `vec<dp<B9, m>>` doesn't implicitly convert to `vec<sp<B9, m>>`
// expect-error: error[E0118]: `2.0s` is in `s`, but the value of `Option<sp<B9, m>>` is in `m`

const D: dp<B9, m> = 1.5m;
type Speed = sp<B9, m/s> in -100.0m/s .. 100.0m/s;

const C1: sp<B1> = 0.1;
var v1: sp<B1> = 0.1;
const C2: sp<B9, m> = D;
var v2: sp<B9, m> = D;
const C3: Speed = 120.0m/s;
var v3: Speed = 120.0m/s;
const C4: sp<B9, m> = 2.0s;
var v4: sp<B9, m> = 2.0s;
var v5: vec<sp<B9, m>> = [D, 1.0m, 1.0m];
var v6: Option<sp<B9, m>> = Some(2.0s);

state main () {
    let l1: sp<B1> = 0.1;
    let l2: sp<B9, m> = D;
    let l3: Speed = 120.0m/s;
    let l4: sp<B9, m> = 2.0s;
    let l5: vec<sp<B9, m>> = [D, 1.0m, 1.0m];
    let l6: Option<sp<B9, m>> = Some(2.0s);
    done;
}

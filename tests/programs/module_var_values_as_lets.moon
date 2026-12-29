// A module-level `var`'s first value is checked and converted as a `let`'s of the same type is,
// and as a `const`'s: the same hint, the same implicit conversions (a narrower `sp` widened, an
// `sp` to a `dp`, in each component and payload), the same `~` rounding and ranges. PROGINIT's
// words are what code that builds each value at run time gives: MAIN compares each `var` with a
// `let` given the same value.

const P: sp<B4, m> = 1.25m;
const N: sp<B2> = -0.75;
type Speed = sp<B9, m/s> in -100.0m/s .. 100.0m/s;
type Fix = { at: vec<dp<B9, m>>, speed: Speed, ok: bool };

var a: sp<B9, m> = P;
var b: dp<B6> = -N;
var c: sp<B1> = ~0.1;
var d: Speed = -12.5m/s;
var e: vec<dp<B9, m>> = [P, -P, 3.0m];
var f: Option<Option<sp<B9, m>>> = Some(Some(P));
var g: Fix = Fix { at: [P, 2.0m, -P], speed: 7.0m/s, ok: true };

// The payload of `o`, or -1 m or -2 m for its `None`s.
sub payload(o: Option<Option<sp<B9, m>>>) -> sp<B9, m> {
    match o {
        Some(inner) => {
            match inner {
                Some(x) => { return x; }
                None => { return -1.0m; }
            }
        }
        None => { return -2.0m; }
    }
}

state main () {
    let a2: sp<B9, m> = P;
    let b2: dp<B6> = -N;
    let c2: sp<B1> = ~0.1;
    let d2: Speed = -12.5m/s;
    let e2: vec<dp<B9, m>> = [P, -P, 3.0m];
    let f2: Option<Option<sp<B9, m>>> = Some(Some(P));
    let g2: Fix = Fix { at: [P, 2.0m, -P], speed: 7.0m/s, ok: true };
    if a != a2 or b != b2 or c != c2 or d != d2 { goto $tests::fail(code: 1); }
    let e1 = e;
    if e1[0] != e2[0] or e1[1] != e2[1] or e1[2] != e2[2] { goto $tests::fail(code: 2); }
    if payload(o: f) != payload(o: f2) or payload(o: f) != 1.25m { goto $tests::fail(code: 3); }
    let g1 = g;
    if g1.at[0] != g2.at[0] or g1.at[1] != g2.at[1] or g1.at[2] != g2.at[2] or g1.speed != g2.speed or g1.ok != g2.ok {
        goto $tests::fail(code: 4);
    }
    goto $tests::pass;
}

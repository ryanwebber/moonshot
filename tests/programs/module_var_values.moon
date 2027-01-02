// A module-level `var` starts at its first value, word by word, however many words it has:
// PROGINIT copies them in. Each value here takes more than one word, or a layout to get right: a
// record of `sp`, `dp`, `bool` and a `vec`; `vec`s built from a narrower const, whose components
// are each widened to the lane; an `Option` with a tag word, one with a niche, and an `Option` of
// an `Option`; and enum variants, alone, in an `Option` and in a record.

const P: sp<B4, m> = 1.0m;
const Q: sp<B4> = 0.5;

enum Mode { Off, Low, High }

type Mixed = { a: sp<B4>, b: dp<B9>, on: bool, c: sp<B9, m>, v: vec<sp<B9, m>> };
type Moded = { on: bool, mode: Mode };

var mixed: Mixed = Mixed { a: -0.25, b: Q, on: true, c: P, v: [P, 2.0m, P] };
var p: vec<sp<B9, m>> = [P, P, P];
var q: vec<dp<B9>> = [Q, -Q, 0.25];
var some_vec: Option<vec<sp<B9, m>>> = Some([1.0m, P, 2.0m]);
var tagged: Option<int> = Some(7);
var niche: Option<bool> = Some(true);
var nested: Option<Option<bool>> = Some(None);
var mode: Mode = Mode::High;
var some_mode: Option<Mode> = Some(Mode::Low);
var moded: Moded = Moded { on: true, mode: Mode::Off };

state main () {
    let m = mixed;
    if m.a != -0.25 or m.b != 0.5 or not m.on or m.c != 1.0m or m.v[1] != 2.0m or m.v[2] != 1.0m {
        goto $tests::fail(code: 1);
    }
    let a = p;
    if a[0] != 1.0m or a[1] != 1.0m or a[2] != 1.0m { goto $tests::fail(code: 2); }
    let b = q;
    if b[0] != 0.5 or b[1] != -0.5 or b[2] != 0.25 { goto $tests::fail(code: 3); }
    match some_vec {
        Some(v) => { if v[0] != 1.0m or v[1] != 1.0m or v[2] != 2.0m { goto $tests::fail(code: 4); } }
        None => { goto $tests::fail(code: 5); }
    }
    match tagged {
        Some(x) => { if x != 7 { goto $tests::fail(code: 6); } }
        None => { goto $tests::fail(code: 7); }
    }
    match niche {
        Some(x) => { if not x { goto $tests::fail(code: 8); } }
        None => { goto $tests::fail(code: 9); }
    }
    match nested {
        Some(inner) => { match inner { Some(_) => { goto $tests::fail(code: 10); } None => {} } }
        None => { goto $tests::fail(code: 11); }
    }
    if mode != Mode::High { goto $tests::fail(code: 12); }
    match some_mode {
        Some(m) => { if m != Mode::Low { goto $tests::fail(code: 13); } }
        None => { goto $tests::fail(code: 14); }
    }
    let d = moded;
    if not d.on or d.mode != Mode::Off { goto $tests::fail(code: 15); }
    goto $tests::pass;
}

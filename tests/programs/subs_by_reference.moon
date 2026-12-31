// A sub reads a record argument in its caller's words when every call passes the one place, and
// passes a part of it on to another sub the same way; a sub's temporaries whose uses don't
// overlap share words.
// expect: ASSRTVAL = 15
type P = { a: int, b: int };
type N = { h: int, p: P };

sub sum(p: P) -> int {
    return wrap(p.a + p.b);
}

sub step(n: N) -> N {
    let s = sum(p: n.p);
    let t = wrap(n.h + s);
    let u = wrap(t - n.p.a);
    return N { h: t, p: P { a: n.p.b, b: wrap(u + n.p.a) } };
}

state main () {
    let n = N { h: 1, p: P { a: 2, b: 3 } };
    let m = step(n: n);
    $tests::exit_with(value: wrap(wrap(m.h + m.p.a) + m.p.b));
    done;
}

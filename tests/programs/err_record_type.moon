// expect-error: error[E0110]: expected `Pair`, found `Vec2`
// expect-error: error[E0110]: expected `Vec2`, found `Pair`
// expect-error: error[E0110]: `==` can't compare records
// Records are their own types: two with the same fields are different, and a record isn't
// compared with `==`.
type Vec2 = { x: int, y: int };
type Pair = { x: int, y: int };

state main () [] {
    let v = Vec2 { x: 1, y: 2 };
    let p: Pair = v;
    take(v: Pair { x: 1, y: 2 });
    if v == v {
        done;
    }
    done;
}

sub take(v: Vec2) {
    return;
}

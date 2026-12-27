// expect-error: error[E0111]: `w` can't be assigned: it's a `let`
// expect-error: error[E0131]: only a variable, or a field or component of one, can be assigned
// expect-error: error[E0110]: expected `int`, found `bool`
// Only a variable, or a field of one, can be assigned; a field of a `let` can't be.
type Vec2 = { x: int, y: int };

state main () [] {
    var v = Vec2 { x: 1, y: 2 };
    let w = v;
    w.x = 3;
    make().x = 4;
    v.x = true;
    done;
}

sub make() -> Vec2 {
    return Vec2 { x: 0, y: 0 };
}

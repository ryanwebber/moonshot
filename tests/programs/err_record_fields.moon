// expect-error: error[E0128]: this `Vec2` is missing field `y`
// expect-error: error[E0127]: `Vec2` has no field `z`
// expect-error: error[E0129]: field `x` of `Vec2` is given more than once
// expect-error: error[E0130]: `Rate` isn't a record type
// expect-error: error[E0127]: `Vec2` has no field `z`
// expect-error: error[E0130]: `int` has no fields
// expect-error: error[E0110]: expected `int`, found `bool`
// A record literal gives every field once, and only fields its record has; a field is read
// from a record.
type Vec2 = { x: int, y: int };
type Rate = sp<B3>;

state main () [] {
    let a = Vec2 { x: 1, z: 2 };
    let b = Vec2 { x: 1, x: 2, y: 3 };
    let c = Rate { x: 1 };
    let d = Vec2 { x: 1, y: 2 };
    let e = d.z;
    let f = d.x.y;
    let g = Vec2 { x: true, y: 2 };
    done;
}

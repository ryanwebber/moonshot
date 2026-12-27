// expect-error: error[E0126]: `Vec2` has two fields named `x`
// expect-error: error[E0121]: type `Node` is defined in terms of itself
// expect-error: error[E0121]: type `A` is defined in terms of itself
// A record names each field once, and can't hold itself, even through another record.
type Vec2 = { x: int, y: int, x: int };
type Node = { value: int, next: Node };
type A = { b: B };
type B = { a: A };

state main () [] {
    let v = Vec2 { x: 1, y: 2 };
    done;
}

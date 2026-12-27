// expect-error: error[E0121]: type `A` is defined in terms of itself
// expect-error: error[E0120]: `int` is a built-in type, so a `type` can't take its name
// expect-error: error[E0101]: `f` is defined more than once
// expect-error: error[E0115]: `Rate` takes no type arguments
// expect-error: error[E0103]: unknown type `f`
type A = B;
type B = A;
type int = sp<B3>;
type Rate = sp<B9>;

sub f(r: Rate<B3>, g: f) {}
type f = int;

state main () [] {
    done;
}

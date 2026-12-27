// expect-error: error[E0104]: unknown name `MISSING`
// expect-error: error[E0104]: unknown name `main`
// expect-error: error[E0104]: unknown name `ONE`
// expect-error: error[E0104]: unknown name `UNDEFINED`
// A `const` names only `const`s, and a name in a body is a local or a `const`.
const A: int = MISSING;
const B: int = main;
const C: int = ONE;
state main () [] {
    let a = UNDEFINED;
    done;
}

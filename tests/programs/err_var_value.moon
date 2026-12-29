// A module-level `var` takes its first value at the fresh start, from a literal, a `const`, or
// minus either, or a record, `vec` or `Option` of those: no arithmetic.
// expect-error: error[E0125]: a module-level `var`'s first value must be a literal, a `const`, minus either, or a record, `vec`, `Some` or `None` of them
var v: vec<int> = [1, 2, 1 + 2];

state main () {
    done;
}

// A module-level `var` takes its first value at the fresh start, from a literal, a `const`, or
// minus either.
// expect-error: error[E0125]: a module-level `var`'s first value must be a literal, a `const`, or minus either
var v: vec<int> = [1, 2, 3];

state main () {
    done;
}

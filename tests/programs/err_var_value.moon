// A module-level `var` takes its first value at the fresh start, from a literal, a `const`, or
// minus either, an enum variant, or a record, `vec` or `Option` of those: no arithmetic. A `Some`
// takes one value, with no name, as it does in code, and what's wrong in each of its arguments
// is reported too.
// expect-error: error[E0125]: a module-level `var`'s first value must be a literal, a `const`, minus either, an enum variant, or a record, `vec`, `Some` or `None` of them
// expect-error: error[E0201]: `Some` has no parameter `x`
// expect-error: error[E0125]: a module-level `var`'s first value must be a literal, a `const`, minus either, an enum variant, or a record, `vec`, `Some` or `None` of them
// expect-error: error[E0203]: `Some` takes one argument, but this gives it 2
var v: vec<int> = [1, 2, 1 + 2];
var s: Option<int> = Some(x: 1 + 2);
var t: Option<int> = Some(1, 2);

state main () {
    done;
}

// expect-error: error[E0125]: a `const`'s value must be a literal, another `const`, or minus either
// expect-error: error[E0125]: a `const`'s value must be a literal, another `const`, or minus either
// expect-error: error[E0125]: a `const`'s value must be a literal, another `const`, or minus either
// A `const`'s value is a literal, another `const`, or minus either: arithmetic isn't supported
// yet.
const ONE: int = 1;
const TWO: int = ONE + ONE;
const ABS: int = abs(-1);
const TWICE: int = --ONE;
state main () [] {
    done;
}

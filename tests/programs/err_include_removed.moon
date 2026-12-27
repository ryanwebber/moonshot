// `inc` is gone until modules arrive; it is now a syntax error. The lexer also rejects the
// quotes around the path, since strings aren't part of the language yet.
// expect-error: 6:1 error[E0002]: unexpected `inc`
// expect-error: 6:5 error[E0001]: unexpected character `"`
// expect-error: 6:16 error[E0001]: unexpected character `"`
inc "other.moon" as other

state main () [] {}

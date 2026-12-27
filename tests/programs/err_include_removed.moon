// `inc` is gone until modules arrive; it is now a syntax error. The lexer also rejects the
// characters of the path, since strings aren't part of the language yet.
// expect-error: 7:1 error[E0002]: unexpected `inc`
// expect-error: 7:5 error[E0001]: unexpected character `"`
// expect-error: 7:11 error[E0001]: unexpected character `.`
// expect-error: 7:16 error[E0001]: unexpected character `"`
inc "other.moon" as other

state main () [] {}

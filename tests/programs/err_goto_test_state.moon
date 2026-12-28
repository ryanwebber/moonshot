// `$tests::pass` takes nothing, and `$tests::fail` a code that's a constant from 1 to 16383, so
// that the run can say which fail fired. Neither has exits: what would come after one never runs.
// expect-error: 15:33 error[E0208]: `0` isn't a fail code
// expect-error: 18:33 error[E0208]: `16384` doesn't fit in `int`
// expect-error: 21:33 error[E0504]: a test's fail code must be a constant
// expect-error: 24:9 error[E0203]: call to `$tests::fail` is missing parameter `code`
// expect-error: 27:27 error[E0201]: `$tests::pass` has no parameter `code`
// expect-error: 30:32 error[E0420]: `$tests::pass` has no exits, so this `then` never runs
// expect-error: 33:41 error[E0813]: `$tests::fail` has no `requires`, so this `else` never runs
// expect-error: 37:23 error[E0808]: `..` keeps the parameters of `main`
// expect-error: 41:5 error[E0804]: `check` is a sub, and only a state can `goto`
state main () {
    let n: int = 2;
    if n == 1 {
        goto $tests::fail(code: 0);
    }
    if n == 2 {
        goto $tests::fail(code: 16384);
    }
    if n == 3 {
        goto $tests::fail(code: n);
    }
    if n == 4 {
        goto $tests::fail();
    }
    if n == 5 {
        goto $tests::pass(code: 1);
    }
    if n == 6 {
        goto $tests::pass then goto main();
    }
    if n == 7 {
        goto $tests::fail(code: 1) else {
            done;
        }
    }
    goto $tests::pass(..);
}

sub check() {
    goto $tests::pass;
}

// `goto S;` with no parentheses is `goto S()`, for any state with no parameters: the program's
// own, a test's, and in a `then`, with arms or the short form.
state main () {
    goto ask then {
        yes => {
            goto wait(for: 1cs) then goto check;
        }
        no => {
            goto $tests::fail(code: 1);
        }
    }
}

state ask ()
  exits {
    yes,
    no,
} {
    exit yes;
}

state check () {
    goto finish;
}

state finish () {
    goto $tests::pass;
}

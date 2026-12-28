// `goto S;` gives no arguments, so a `goto` written bare to a state with parameters is missing
// them, and the error says to write the parentheses: for the program's own states and the
// runtime's alike.
// expect-error: 9:9 error[E0203]: call to `count` is missing parameter `n`
// expect-error: 11:5 error[E0203]: call to `abort` is missing parameter `alarm`
state main () {
    let ready: bool = true;
    if ready {
        goto count;
    }
    goto abort;
}

state count (n: int) {
    done;
}

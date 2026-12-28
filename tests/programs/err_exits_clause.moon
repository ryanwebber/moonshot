// A state's exits are one braced list, given once.
// expect-error: error[E0814]: `wait` has a second `exits`
state main () {
    goto wait(n: 1) then {
        a => { done; }
        b => { done; }
    }
}

state wait (n: int) exits { a, } exits { b, } {
    exit a;
}

// A state's exits are one braced list, given once.
// expect-error: error[E0814]: `hold` has a second `exits`
state main () {
    goto hold(n: 1) then {
        a => { done; }
        b => { done; }
    }
}

state hold (n: int) exits { a, } exits { b, } {
    exit a;
}

// The arms of a `then` handle each exit of the target once, like a `match`, binding a name or
// `_` for each of its values, or `..` for none.
// expect-error: error[E0421]: this `then` doesn't handle exit `timed_out` of `await_lock`
// expect-error: error[E0421]: exit `locked` is handled twice
// expect-error: error[E0421]: `await_lock` has no exit `lost`
// expect-error: error[E0421]: exit `locked` has 1 value, and this arm binds 2
state main () {
    goto await_lock(n: 1) then {
        locked(alt) => { done; }
    }
}

state twice () {
    goto await_lock(n: 1) then {
        locked(alt) => { done; }
        locked(..) => { done; }
        timed_out => { done; }
    }
}

state unknown () {
    goto await_lock(n: 1) then {
        locked(_) => { done; }
        timed_out => { done; }
        lost => { done; }
    }
}

state binds () {
    goto await_lock(n: 1) then {
        locked(alt, rate) => { done; }
        timed_out => { done; }
    }
}

state await_lock (n: int) exits { locked(alt: int), timed_out, } {
    if n > 0 {
        exit locked(alt: n);
    }
    exit timed_out;
}

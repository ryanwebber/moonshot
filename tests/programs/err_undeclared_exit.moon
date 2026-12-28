// `exit` names one of the state's own exits. An arm has none: it runs after its target exited.
// expect-error: error[E0422]: `plain` declares no exits
// expect-error: error[E0422]: `wait` has no exit `timed_out`
// expect-error: error[E0422]: an arm has no exits of its own
// expect-error: error[E0422]: `twice` declares the exit `elapsed` twice
state main () {
    goto plain();
}

state plain () {
    exit elapsed;
}

state wait (n: int) exits { elapsed, } {
    if n > 1 {
        exit timed_out;
    }
    goto tick() then {
        elapsed => { exit elapsed; }
    }
}

state tick () exits { elapsed, } {
    exit elapsed;
}

state twice () exits { elapsed, elapsed, } {
    done;
}

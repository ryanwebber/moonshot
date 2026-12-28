// `exit` names one of the state's own exits. An arm's are its home's: those of the state it's in.
// expect-error: error[E0422]: `plain` declares no exits
// expect-error: error[E0422]: `hold` has no exit `timed_out`
// expect-error: error[E0422]: `main` declares no exits
// expect-error: error[E0422]: `hold` has no exit `stopped`
// expect-error: error[E0422]: `twice` declares the exit `elapsed` twice
state main () {
    goto tick() then {
        elapsed => { exit elapsed; }
    }
}

state plain () {
    exit elapsed;
}

state hold (n: int) exits { elapsed, } {
    if n > 1 {
        exit timed_out;
    }
    goto tick() then {
        elapsed => {
            if n > 2 {
                exit stopped;
            }
            exit elapsed;
        }
    }
}

state tick () exits { elapsed, } {
    exit elapsed;
}

state twice () exits { elapsed, elapsed, } {
    done;
}

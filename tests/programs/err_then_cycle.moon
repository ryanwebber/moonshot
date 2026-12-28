// Each `goto … then` saves a return with its target until the target exits. One that reaches
// its own state again through more of them would save returns without end.
// expect-error: error[E0425]: these `goto … then`s go round in a cycle: `ping` → `pong` → `ping`
state main () {
    goto ping(n: 1) then {
        over => { done; }
    }
}

state ping (n: int) exits { over, } {
    goto pong(n: n) then {
        over => { done; }
    }
}

state pong (n: int) exits { over, } {
    goto ping(n: n) then {
        over => { done; }
    }
}

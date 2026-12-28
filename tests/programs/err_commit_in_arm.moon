// An arm can't commit an action: a restart while it runs runs it again from its start, so what
// must happen once belongs in a named state.
// expect-error: error[E0424]: an arm can't commit an action
// expect-error: error[E0424]: an arm can't commit an action
state main () {
    goto hold(n: 1) then {
        elapsed => {
            commit fire();
            done;
        }
    }
}

state other () {
    goto hold(n: 2) then {
        elapsed => {
            commit {
                fire();
            }
            done;
        }
    }
}

state hold (n: int) exits { elapsed, } {
    exit elapsed;
}

sub fire() once {
    var x: int = 0;
    commit {
        @asm TS (x);
    }
}

// An abort program's job runs in one stretch and can't fail: no wait, no action and no check that
// range analysis leaves in. A `once` sub's action is reported where the job commits the call.
// expect-error: error[E0916]: a check that can fail in an abort program's job
// expect-error: error[E0916]: an action in an abort program's job
// expect-error: error[E0916]: an action in an abort program's job
// expect-error: error[E0916]: a wait in an abort program's job
sub fire(n: int) once {
    commit {
        @asm CA (n);
    }
}

job WORK(priority: 10) {
    state start () {
        done;
    }
}

job SAFING(priority: 30) {
    state start () {
        var n: int = 16000;
        n = n + 1000;
        commit fire(n: n);
        commit {
            @asm CA (n);
        }
        goto settle(n: n);
    }

    state settle (n: int) {
        goto wait(for: 1cs) then goto start;
    }
}

program P1(number: 1, abort: SAFE) { WORK }

program SAFE(number: 70) { SAFING }

state main () {
    goto $program::select(next: P1);
}

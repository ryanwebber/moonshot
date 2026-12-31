// A state, a sub or a task's run over its budget. A task's run pays `TASKNEXT` and `TASKAT` at
// this program's sizes, so the error lists the runtime's calls.
// expect-error: 13:9 error[E1002]: task TICK's run: WCET 838 mct, over its budget of 5ms (426⅔ mct) by 411⅓ mct
// expect-error: 19:5 error[E1002]: sub add: WCET 33 mct, over its budget of 10mct by 23 mct
// expect-error: 25:11 error[E1002]: job SLOW's state start, dispatched: WCET 1013 mct, over its budget of 1ms (85⅓ mct) by 927⅔ mct
type Count = int in 0 .. 100;

var runs: Count = 0;     // TICK's
var holds: Count = 0;    // SLOW's

task TICK (every: 10cs) {
    @budget(5ms)
    sub run() {
        runs = saturate((runs + 1) as Count);
    }
}

@budget(10mct)
sub add(a: Count, b: Count) -> Count {
    return saturate((a + b) as Count);
}

job SLOW (priority: 20) {
    @budget(1ms)
    state start () {
        holds = add(a: holds, b: 1);
        goto wait(for: 1cs) then goto start;
    }
}

program P01 (number: 1) { SLOW, TICK }

state main () {
    goto $program::select(next: P01);
}

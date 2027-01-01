// A select in a save: P63 lists COUNTER, KEEP and the task TICK, P64 lists KEEP, LATE and TOCK.
// COUNTER selects P64 while KEEP sleeps, and the save stops COUNTER (itself), disarms TICK, starts
// LATE and arms TOCK at now, and KEEP, in both, goes on. A restart anywhere redoes the save from
// the top, SELECTP included, which leaves what the first try left, so KEEP starts once, LATE runs
// once, COUNTER never runs again and TICK not once more. The restart points: the select staged,
// SELECTP's merge and its SELTODO write (mid-save), and then the steps CHANJOB does after the save,
// which a restart goes on with: a row's step, the stop of COUNTER, the disarm of TICK, and between
// two steps.
// expect: TESTW0 = 1
// expect: TESTW2 = 50
// expect: TESTW3 = 1
// expect: TESTW4 = 7
// expect: TESTW5 = 8
// expect: SELPROG = 2
// expect: MODREG = 64
// restart-at: SELECTP, hit 2
// restart-at: SELMWORD, hit 2, after 3 cycles
// restart-at: SELTWORD, hit 2, after 2 cycles
// restart-at: SELDO, hit 3, after 3 cycles
// restart-at: SELDJOFF, hit 1, after 2 cycles
// restart-at: SELDTOFF, hit 1, after 2 cycles
// restart-at: CHJSTEP, hit 2
// expect-timing: E1006

type Starts = int in 0 .. 10;

var keep_starts: Starts = 0;    // KEEP's
var ticks: Starts = 0;          // TICK's
var late_ticks: Starts = 0;     // LATE's: TICK's runs when P64 was selected
var late_runs: Starts = 0;      // LATE's

job COUNTER(priority: 12) {
    state start () {    // KEEP outranks it, so it runs once KEEP sleeps
        $tests::set_raw(slot: 0, value: 1);
        goto $program::select(next: P64);
    }
}

job KEEP(priority: 13) {
    state start () {
        keep_starts = saturate((keep_starts + 1) as Starts);
        goto step(k: 0);
    }

    state step (k: int) {
        if late_runs == 0 {    // a restart can hold the select back past one wait
            if k < 4 {
                goto wait(for: 4cs) then goto step(k: k + 1);
            }
            goto $tests::fail(code: 2);    // the select never came
        }
        $tests::set_raw(slot: 3, value: keep_starts as int);
        if ticks != late_ticks {
            goto $tests::fail(code: 1);    // TICK ran after the select disarmed it
        }
        done;
    }
}

job LATE(priority: 14) {
    state start () {
        $tests::set_raw(slot: 2, value: 50);
        late_ticks = ticks;
        late_runs = 1;
        done;
    }
}

task TICK(every: 3cs) {
    sub run() {
        $tests::set_raw(slot: 4, value: 7);
        ticks = saturate((ticks + 1) as Starts);
    }
}

task TOCK(every: 1cs) {
    sub run() {
        $tests::set_raw(slot: 5, value: 8);
        $core::disarm(TOCK);
    }
}

program P63(number: 63) { COUNTER, KEEP, TICK }

program P64(number: 64) { KEEP, LATE, TOCK }

state main () {
    goto $program::select(next: P63);
}

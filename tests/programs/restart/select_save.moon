// The restart twin of select_save.moon: main's save stops X, starts B and D, arms BEEP and
// selects P1, so the select's steps leave B stopped and BEEP disarmed (P1 doesn't list them), X
// stopped and D started. A restart anywhere in the save redoes it from the top, and one in a step
// after it (CHANJOB's, before it dispatches) leaves the step to be done again: either way CHECK
// sees the atomic select's result. The restart points: the select (SELECTP), its masks (SELTWORD),
// a step (SELDO), the stop of a job (SELDJOFF) and of a task (SELDTOFF), and CHANJOB's steps.
// expect: TESTW0 = 1
// expect: SELPROG = 1
// expect: MODREG = 1
// restart-at: SELECTP, hit 1
// restart-at: SELTWORD, hit 1, after 2 cycles
// restart-at: SELDO, hit 2, after 3 cycles
// restart-at: SELDJOFF, hit 1, after 2 cycles
// restart-at: SELDTOFF, hit 1, after 2 cycles
// restart-at: CHJSTEP, hit 1
type Runs = int in 0 .. 1;

var x_runs: Runs = 0;    // X's
var b_runs: Runs = 0;    // B's
var d_runs: Runs = 0;    // D's
var beeps: Runs = 0;     // BEEP's

job X(priority: 12) {
    state start () {
        x_runs = 1;
        done;
    }
}

job B(priority: 13, period: 100cs) {
    state start () {
        b_runs = 1;
        goto $program::select(next: P2);
    }
}

job D(priority: 14) {
    state start () {
        d_runs = 1;
        done;
    }
}

task BEEP {
    sub run () {
        beeps = 1;
    }
}

job CHECK(priority: 11) {
    state start () {
        goto wait(for: 4cs) then goto check;
    }

    state check () {
        if x_runs != 0 {
            goto $tests::fail(code: 1);
        }
        if b_runs != 0 {
            goto $tests::fail(code: 2);
        }
        if beeps != 0 {
            goto $tests::fail(code: 3);
        }
        if d_runs != 1 {
            goto $tests::fail(code: 4);
        }
        $tests::set_raw(slot: 0, value: 1);
        goto $tests::pass;
    }
}

program P1(number: 1) { X, CHECK }

program P2(number: 2) { B, BEEP }

state main () {
    $core::stop(X);
    $core::start(B);
    $core::arm(BEEP, at: $clock::now());
    $core::start(D);
    $core::select(P1);
    done;
}

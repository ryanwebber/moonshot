// One save that selects P1 applies the select first, then its stops, then its starts and arms
// (jobs proposal, decision 4). So its stop of X, which P1 lists, keeps X stopped although the
// select would start it; its start of B and arm of BEEP, which only P2 lists, are refused, as P1
// is selected; and its start of D, in no program, takes. MAIN is in no program, so it may run in
// P2 and none of this is an error (E0918). CHECK, in P1, sees what ran.
// expect: TESTW0 = 1
// expect: SELPROG = 1
// expect: MODREG = 1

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

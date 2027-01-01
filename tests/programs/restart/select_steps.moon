// A select whose walk takes several CHANJOB steps, with a task running in it (load.md 5.1, 5.6).
// SEL, in P1, selects P2, which lists four tasks besides TICK, so CHANJOB steps their rows after
// the save, and TICK, every 4 cs and in both programs, can run between the steps. Once SEL has
// looked, each TICK run disarms OLD, P1's, and arms NEW, P2's one-shot (refused until P2 is
// selected), so its saves catch those rows up before they change them. FIRST, P2's first job,
// sees TICK ran between SEL's last look and its own start; NEW runs, OLD doesn't after the
// select, and each of P2's tasks runs.
// restart-at: SELECTP, hit 2
// restart-at: SELDO, hit 4, after 3 cycles
// restart-at: CHJSTEP, hit 3
// expect-timing: E1006

type Count = int in 0 .. 1000;

var ticks: Count = 0;     // TICK's
var before: Count = 0;    // SEL's: ticks when it selected
var looked: Count = 0;    // SEL's: 1 once it has
var picked: Count = 0;    // SEL's: 1 from the save that selects
var late: Count = 0;      // OLD's: 1 once it ran after that save
var news: Count = 0;      // NEW's
var a_runs: Count = 0;    // A's
var b_runs: Count = 0;    // B's
var c_runs: Count = 0;    // C's

job SEL(priority: 10) {
    state start () {
        goto wait(for: 2cs) then goto pick;
    }

    state pick () {
        before = ticks;
        looked = 1;
        picked = 1;
        $core::select(P2);    // in this save, with picked
        done;
    }
}

job FIRST(priority: 12) {
    state start () {
        if ticks <= before {
            $core::select(P00);
            goto $tests::fail(code: 1);    // no TICK in the walk
        }
        goto wait(for: 4cs) then goto check;
    }

    state check () {
        if news == 0 {
            $core::select(P00);
            goto $tests::fail(code: 2);
        }
        if late != 0 {
            $core::select(P00);
            goto $tests::fail(code: 3);    // OLD ran after the select
        }
        if a_runs == 0 or b_runs == 0 or c_runs == 0 {
            $core::select(P00);
            goto $tests::fail(code: 4);
        }
        $core::select(P00);    // ends the periodic tasks, so the program ends
        goto $tests::pass;
    }
}

task TICK(every: 4cs) {
    sub run () {
        ticks = saturate((ticks + 1) as Count);
        if looked == 1 and news == 0 {    // P1 refuses NEW's arm, so it tries each run
            $core::disarm(OLD);
            $core::arm(NEW, at: $clock::now() + 1cs);
        }
    }
}

task OLD(every: 4cs) {
    sub run () {
        if picked == 1 {
            late = 1;
        }
    }
}

task NEW {
    sub run () {
        news = saturate((news + 1) as Count);
    }
}

task A(every: 10cs) {
    sub run () {
        a_runs = saturate((a_runs + 1) as Count);
    }
}

task B(every: 10cs) {
    sub run () {
        b_runs = saturate((b_runs + 1) as Count);
    }
}

task C(every: 10cs) {
    sub run () {
        c_runs = saturate((c_runs + 1) as Count);
    }
}

program P1(number: 1) { SEL, TICK, OLD }

program P2(number: 2) { FIRST, TICK, NEW, A, B, C }

state main () {
    goto $program::select(next: P1);
}

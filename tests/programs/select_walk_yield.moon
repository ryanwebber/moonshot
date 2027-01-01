// A select's walk is charged to the switch: SEL's save selects P2, which lists five periodic tasks
// P1 doesn't, so CHANJOB steps their rows, arming each at now, at the yield as SEL enters its next
// state, before it dispatches SEL again (load.md 5.5). The run checks that yield against the
// static switch, which bounds every step of the walk.
// expect-timing: E1008

type Count = int in 0 .. 1000;

var a_runs: Count = 0;    // A's
var b_runs: Count = 0;    // B's
var c_runs: Count = 0;    // C's
var d_runs: Count = 0;    // D's
var e_runs: Count = 0;    // E's

job SEL(priority: 10, period: 100cs) {
    state start () {
        $core::select(P2);
        goto check;
    }

    state check () {
        goto wait(for: 2cs) then goto last;
    }

    state last () {
        $core::select(P00);    // ends the periodic tasks, so the program ends
        if a_runs == 0 or e_runs == 0 {
            goto $tests::fail(code: 1);
        }
        goto $tests::pass;
    }
}

task A(every: 50cs) {
    sub run () {
        a_runs = saturate((a_runs + 1) as Count);
    }
}

task B(every: 50cs) {
    sub run () {
        b_runs = saturate((b_runs + 1) as Count);
    }
}

task C(every: 50cs) {
    sub run () {
        c_runs = saturate((c_runs + 1) as Count);
    }
}

task D(every: 50cs) {
    sub run () {
        d_runs = saturate((d_runs + 1) as Count);
    }
}

task E(every: 50cs) {
    sub run () {
        e_runs = saturate((e_runs + 1) as Count);
    }
}

program P1(number: 1) { SEL }

program P2(number: 2) { SEL, A, B, C, D, E }

state main () {
    goto $program::select(next: P1);
}

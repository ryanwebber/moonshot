// A select's walk steps only the rows some program lists (SELALL, runtime/sched/select.agc): five
// jobs in no program, U1 to U5, run all through SEL's select of P2, and the switch bounds the walk
// with P2's three rows, not the ten there are. The run checks the yield where CHANJOB walks
// against that switch, as select_walk_yield.moon does, and that the select left U1 to U5 running.
// expect-timing: E1008

type Count = int in 0 .. 1000;

var runs: Count = 0;     // A's
var ticks: Count = 0;    // U5's
var over: bool = false;  // SEL's: U1 to U5 end at their next wake

job SEL(priority: 10, period: 100cs) {
    state start () {
        $core::select(P2);
        goto check(seen: ticks);
    }

    state check (seen: Count) {
        goto wait(for: 60cs) then goto last(seen: seen);
    }

    state last (seen: Count) {
        $core::select(P00);    // ends the periodic tasks
        if runs == 0 {
            goto $tests::fail(code: 1);
        }
        if ticks == seen {
            goto $tests::fail(code: 2);
        }
        over = true;
        goto $tests::pass;
    }
}

task A(every: 50cs) {
    sub run () {
        runs = saturate((runs + 1) as Count);
    }
}

task B(every: 50cs) {
    sub run () {
    }
}

job U1(priority: 1) {
    state start () {
        if over {
            done;
        }
        goto wait(for: 50cs) then goto start;
    }
}

job U2(priority: 2) {
    state start () {
        if over {
            done;
        }
        goto wait(for: 50cs) then goto start;
    }
}

job U3(priority: 3) {
    state start () {
        if over {
            done;
        }
        goto wait(for: 50cs) then goto start;
    }
}

job U4(priority: 4) {
    state start () {
        if over {
            done;
        }
        goto wait(for: 50cs) then goto start;
    }
}

job U5(priority: 5) {
    state start () {
        if over {
            done;
        }
        ticks = saturate((ticks + 1) as Count);
        goto wait(for: 50cs) then goto start;
    }
}

program P1(number: 1) { SEL }

program P2(number: 2) { SEL, A, B }

state main () {
    $core::start(U1);
    $core::start(U2);
    $core::start(U3);
    $core::start(U4);
    $core::start(U5);
    goto $program::select(next: P1);
}

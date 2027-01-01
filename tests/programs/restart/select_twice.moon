// A select that lands mid-walk (load.md 5.3, B3). PA lists the job R and the one-shot U, PB
// lists neither, PC lists both. S, in PA, arms U for later, then in one save arms T at now and
// the three D tasks and selects PB: the arms make the save outlast a centisecond, so T is due
// when it ends, and T's run, at CHANJOB's first RELINT, selects PC before CHANJOB has stepped R's
// or U's row. Selecting PB then PC at once would have stopped R and disarmed U, and PC starts R
// again and leaves U disarmed, so the steps must do the same: R starts a second time and U never
// runs.
// restart-at: SELECTP, hit 3
// restart-at: SELMWORD, hit 3
// restart-at: CHJSTEP, hit 1
// restart-at: CHJSTEP, hit 2, after 3 cycles
// expect-timing: E1006 E1009

type Count = int in 0 .. 100;

var r_starts: Count = 0;    // R's
var u_runs: Count = 0;      // U's

job S(priority: 12) {
    state start () {
        goto wait(for: 1cs) then goto settle;
    }

    state settle () {    // R starts first, however late a restart makes it
        if r_starts == 0 {
            goto wait(for: 1cs) then goto settle;
        } else {
            $core::arm(U, at: $clock::now() + 8cs);
            goto pick;
        }
    }

    state pick () {
        $core::arm(T, at: $clock::now());
        $core::arm(D1, at: $clock::now() + 20cs);
        $core::arm(D2, at: $clock::now() + 20cs);
        $core::arm(D3, at: $clock::now() + 20cs);
        $core::select(PB);    // in this save, after the arms
        done;
    }
}

job R(priority: 8) {
    state start () {
        r_starts = saturate((r_starts + 1) as Count);
        goto idle;
    }

    state idle () {
        goto wait(for: 2cs) then goto idle;
    }
}

job CHECK(priority: 10) {
    state start () {
        goto wait(for: 8cs) then goto check;    // past U's time
    }

    state check () {
        if r_starts != 2 {
            $core::select(P00);
            goto $tests::fail(code: 1);    // R went on from where it was
        }
        if u_runs != 0 {
            $core::select(P00);
            goto $tests::fail(code: 2);    // U stayed armed
        }
        $core::select(P00);    // ends R and the D tasks, so the program ends
        goto $tests::pass;
    }
}

task T {
    sub run () {
        $core::select(PC);
    }
}

task U {
    sub run () {
        u_runs = saturate((u_runs + 1) as Count);
    }
}

task D1 {
    sub run () {}
}

task D2 {
    sub run () {}
}

task D3 {
    sub run () {}
}

program PA(number: 1) { S, R, U, T, D1, D2, D3 }

program PB(number: 2) { T, D1, D2, D3 }

program PC(number: 3) { CHECK, R, U, T, D1, D2, D3 }

state main () {
    goto $program::select(next: PA);
}

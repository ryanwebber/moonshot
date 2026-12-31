// A select stops each running job the new program doesn't list. WAITER and SWITCH are in P1;
// WAITER counts a tick every 5 cs. SWITCH selects P2, which lists only LATE, so the save stops
// WAITER mid-wait; LATE sees its count no longer move.
// expect: TESTW0 = 1
// expect: SELPROG = 2
// expect: MODREG = 2

type Count = int in 0 .. 1000;

var ticks: Count = 0;    // WAITER's
var seen: Count = 0;     // LATE's

job WAITER(priority: 12) {
    state start () {
        goto tick;
    }

    state tick () {
        ticks = saturate((ticks + 1) as Count);
        goto wait(for: 5cs) then goto tick;
    }
}

job SWITCH(priority: 11) {
    state start () {
        goto wait(for: 12cs) then goto go;
    }

    state go () {
        goto $program::select(next: P2);
    }
}

job LATE(priority: 13) {
    state start () {
        seen = ticks;
        goto wait(for: 15cs) then goto check;
    }

    state check () {
        if ticks != seen {
            goto $tests::fail(code: 1);
        }
        $tests::set_raw(slot: 0, value: 1);
        goto $tests::pass;
    }
}

program P1(number: 1) { WAITER, SWITCH }

program P2(number: 2) { LATE }

state main () {
    goto $program::select(next: P1);
}

// Two jobs in programs that never run together store to `a` and `b` through one sub, `set`: FIRST
// in P1, SECOND in P2. Its code is the same in both, so the jobs share one copy of it, which
// writes the working copy the two writers share. WATCH, a task both programs list, reads them.
type Small = int in 0 .. 100;

var a: Small = 0;        // FIRST's in P1, SECOND's in P2
var b: Small = 0;
var seen: int = 0;       // WATCH's: a + b at its last run

sub set(x: Small) {
    a = x;
    b = saturate((x + 1) as Small);
}

task WATCH (every: 10cs) {
    sub run() {
        seen = a + b;
    }
}

job FIRST (priority: 10) {
    state start () {
        set(x: 3);
        goto look(k: 0);
    }

    state look (k: int) {
        if seen == 7 {
            goto $program::select(next: P2);
        }
        if k < 20 {
            goto wait(for: 10cs) then goto look(k: k + 1);
        }
        goto $tests::fail(code: 1);
    }
}

job SECOND (priority: 10) {
    state start () {
        set(x: 20);
        goto look(k: 0);
    }

    state look (k: int) {
        if seen == 41 {
            if a != 20 or b != 21 {
                goto $tests::fail(code: 2);
            }
            $core::disarm(WATCH);
            goto $tests::pass;
        }
        if k < 20 {
            goto wait(for: 10cs) then goto look(k: k + 1);
        }
        goto $tests::fail(code: 3);
    }
}

program P1 (number: 1) { FIRST, WATCH }

program P2 (number: 2) { SECOND, WATCH }

state main () {
    goto $program::select(next: P1);
}

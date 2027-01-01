// A shared sub (one copy for every job that calls it) holds its words only during a call, so
// they share with another job's words only where no switch keeps those. FIRST and SECOND each
// hold four values across a wait in `hold`, then check them and call `twice` in `check`. While
// one job waits, the other calls `twice`: had its words taken the waiting job's, a check fails.
// expect: TESTW0 = 2
// expect: TESTW1 = 2
// expect-timing: E1006

type Count = int in 0 .. 3;

sub twice(x: int) -> int {
    let y = wrap(x + x);
    return y;
}

job FIRST(priority: 12) {
    state start () {
        goto hold(n: 0, a: 11, b: 12, c: 13, d: 14);
    }

    state hold (n: Count, a: int, b: int, c: int, d: int) {
        goto wait(for: 2cs) then goto check(n: n, a: a, b: b, c: c, d: d);
    }

    state check (n: Count, a: int, b: int, c: int, d: int) {
        if a != 11 or b != 12 or c != 13 or d != 14 or twice(x: 50) != 100 {
            goto $tests::fail(code: 1);
        }
        if n < 2 {
            goto hold(n: (n + 1) as Count, a: a, b: b, c: c, d: d);
        }
        $tests::set_raw(slot: 0, value: n as int);
        done;
    }
}

job SECOND(priority: 12) {
    state start () {
        goto hold(n: 0, a: 21, b: 22, c: 23, d: 24);
    }

    state hold (n: Count, a: int, b: int, c: int, d: int) {
        goto wait(for: 1cs) then goto check(n: n, a: a, b: b, c: c, d: d);
    }

    state check (n: Count, a: int, b: int, c: int, d: int) {
        if a != 21 or b != 22 or c != 23 or d != 24 or twice(x: 70) != 140 {
            goto $tests::fail(code: 2);
        }
        if n < 2 {
            goto hold(n: (n + 1) as Count, a: a, b: b, c: c, d: d);
        }
        $tests::set_raw(slot: 1, value: n as int);
        done;
    }
}

state main () {
    $core::start(FIRST);
    $core::start(SECOND);
    done;
}

// Jobs that run together share the words of yield-free subs (rule 3), but not words that
// are live across a switch. FIRST and SECOND each call twice, which holds its words only
// between the call and its return, and each holds a tag across its waits. The two calls'
// words overlay; the tags don't. A wrong sum or a tag that isn't its own fails the test.
// expect: TESTW0 = 3
// expect: TESTW1 = 4
// expect-timing: E1006

type Count = int in 0 .. 4;

sub twice(x: int) -> int {
    let y = wrap(x + x);
    return y;
}

job FIRST(priority: 12) {
    state start () {
        goto step(n: 0, tag: 100);
    }

    state step (n: Count, tag: int) {
        if twice(x: tag) != 200 {
            goto $tests::fail(code: 1);
        }
        if n < 3 {
            goto wait(for: 2cs) then goto step(n: (n + 1) as Count, tag: tag);
        }
        $tests::set_raw(slot: 0, value: n as int);
        done;
    }
}

job SECOND(priority: 12) {
    state start () {
        goto step(n: 0, tag: 300);
    }

    state step (n: Count, tag: int) {
        if twice(x: tag) != 600 {
            goto $tests::fail(code: 2);
        }
        if n < 4 {
            goto wait(for: 1cs) then goto step(n: (n + 1) as Count, tag: tag);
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

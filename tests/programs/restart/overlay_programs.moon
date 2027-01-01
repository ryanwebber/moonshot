// Jobs of programs that never run together share words (rule 5); jobs of one program don't.
// P63 lists FIRST and SECOND, which each hold a tag across their waits; FIRST then selects P64,
// while SECOND sleeps, and the select stops SECOND. P64's THIRD holds its own tag across its
// waits in the words FIRST's and SECOND's held. A tag that isn't its own fails the test. The select
// comes at SECOND's 16th step spread over the banks, and a GOJAM can put it off to the 19th, so
// SECOND counts to 40 before it says the select never came.
// expect: TESTW0 = 3
// expect: TESTW1 = 300
// expect: MODREG = 64
// expect-timing: E1006

type Count = int in 0 .. 50;

job FIRST(priority: 12) {
    state start () {
        goto step(n: 0, tag: 100);
    }

    state step (n: Count, tag: int) {
        if tag != 100 {
            goto $tests::fail(code: 1);
        }
        if n < 3 {
            goto wait(for: 2cs) then goto step(n: (n + 1) as Count, tag: tag);
        }
        $tests::set_raw(slot: 0, value: n as int);
        goto $program::select(next: P64);
    }
}

job SECOND(priority: 13) {
    state start () {
        goto step(n: 0, tag: 200);
    }

    state step (n: Count, tag: int) {
        if tag != 200 {
            goto $tests::fail(code: 2);
        }
        if n < 40 {
            goto wait(for: 1cs) then goto step(n: (n + 1) as Count, tag: tag);
        }
        goto $tests::fail(code: 3);    // the select never stopped it
    }
}

job THIRD(priority: 12) {
    state start () {
        goto step(n: 0, tag: 300);
    }

    state step (n: Count, tag: int) {
        if tag != 300 {
            goto $tests::fail(code: 4);
        }
        if n < 3 {
            goto wait(for: 2cs) then goto step(n: (n + 1) as Count, tag: tag);
        }
        $tests::set_raw(slot: 1, value: tag);
        done;
    }
}

program P63(number: 63) { FIRST, SECOND }

program P64(number: 64) { THIRD }

state main () {
    goto $program::select(next: P63);
}

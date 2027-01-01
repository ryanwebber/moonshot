// A module-level `var` with a writer in each of two programs that never run together: COUNT in
// P1, MORE in P2. They share its working copy. COUNT's goto saves publish its count, and its last
// state selects P2, whose save stops COUNT and starts MORE, so MORE's entry loads what COUNT last
// committed. A restart anywhere redoes from the last save: a store COUNT made since is dropped,
// and the select's save, redone from the top, publishes the same count again. KEEP, in no
// program, only reads it, and sees the count only grow. It polls every 5 cs above COUNT, so COUNT,
// the lowest job, may loop without sleeping.
// restart-at: COUNT.tally.body, hit 2    # stored, not yet saved
// restart-at: COUNT.tally.save, hit 2, after 4 cycles    # mid-save
// restart-at: SELECTP, hit 1, after 3 cycles    # the select's save, after the publish
// restart-at: MORE.start.entry, hit 1, after 6 cycles    # the copy loaded
// restart-at: MORE.start.body, hit 1    # MORE's store, not yet saved
// expect: TESTW0 = 3
// expect: TESTW1 = 13
// expect: TESTW2 = 13

var count: int = 0;

job COUNT (priority: 10) {
    state start () {
        goto tally(n: 1);
    }

    state tally (n: int) {
        count = count + 1;
        if n < 3 {
            goto tally(n: n + 1);
        }
        $tests::set_raw(slot: 0, value: count);
        goto $program::select(next: P2);
    }
}

job MORE (priority: 11) {
    state start () {
        count = count + 10;
        $tests::set_raw(slot: 1, value: count);
        done;
    }
}

job KEEP (priority: 12) {
    state start () {
        goto look(last: 0, k: 0);
    }

    state look (last: int, k: int) {
        let now = count;
        if now < last {
            goto $tests::fail(code: 1);    // a dropped store was seen
        }
        if now == 13 {
            $tests::set_raw(slot: 2, value: now);
            done;
        }
        if k < 20 {
            goto wait(for: 5cs) then goto look(last: now, k: k + 1);
        }
        goto $tests::fail(code: 2);    // MORE never ran
    }
}

program P1 (number: 1) { COUNT }

program P2 (number: 2) { MORE }

state main () {
    $core::start(KEEP);
    goto $program::select(next: P1);
}

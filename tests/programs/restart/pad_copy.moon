// A pad var's first value is the ground's: the fresh start stores none, and a GOJAM leaves it be.
// TALLY reads `count` after storing to it, so it works on a working copy, which each entry loads
// from the committed words: the first from the pad load itself. A restart before the first save
// loads the copy from the pad again, and the count goes on from 40.
// pad: count = 40
// restart-at: TALLY.tally.entry, hit 1, after 20 cycles    # the copy loaded from the pad
// restart-at: TALLY.tally.body, hit 1    # count stored, not yet saved
// restart-at: TALLY.tally.save, hit 2, after 4 cycles    # mid-save
// expect: TESTW0 = 43
// expect: TESTW1 = 43
// expect: TESTW2 = 40

pad var count: int;

job TALLY (priority: 10) {
    state start () {
        goto tally(n: 1);
    }

    state tally (n: int) {
        if n == 1 {
            $tests::set_raw(slot: 2, value: count);
        }
        count = count + 1;
        if n < 3 {
            goto tally(n: n + 1);
        }
        $tests::set_raw(slot: 0, value: count);
        $core::start(LOOK);
        done;
    }
}

job LOOK (priority: 15, period: 100cs) {
    state start () {
        $tests::set_raw(slot: 1, value: count);
        done;
    }
}

state main () {
    $core::start(TALLY);
    done;
}

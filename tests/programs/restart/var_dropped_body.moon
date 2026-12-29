// A restart drops what a body stored to a module-level `var` since its state's entry: the entry
// loads the writer's working copy from what the last save committed, so the body runs again from
// there. Without the copy, a restart after `count = count + 1` and before the save would count
// twice. LOOK, which TALLY's last save starts, reads what that save committed.
// restart-at: TALLY.tally.body, hit 2    # count stored, not yet saved
// restart-at: TALLY.tally.save, hit 2, after 4 cycles    # mid-save
// restart-at: TALLY.tally.entry, hit 3, after 20 cycles    # the copy loaded
// expect: TESTW0 = 3
// expect: TESTW1 = 3

var count: int = 0;

job TALLY (priority: 10) {
    state start () {
        goto tally(n: 1);
    }

    state tally (n: int) {
        count = count + 1;
        if n < 3 {
            goto tally(n: n + 1);
        }
        $tests::set_raw(slot: 0, value: count);
        $core::start(LOOK);
        done;
    }
}

job LOOK (priority: 15) {
    state start () {
        $tests::set_raw(slot: 1, value: count);
        done;
    }
}

state main () {
    $core::start(TALLY);
    done;
}

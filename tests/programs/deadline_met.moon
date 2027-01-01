// A deadline that holds: STEER wakes every 25 cs and responds within 26 cs, with LOW's short
// state below it and the DSKY above. 26 cs is the least whole deadline that holds: the wake's
// worst response is 21736 mct, 442 under it. It passes on its third wake.
// expect: TESTW0 = 3
type Count = int in 0 .. 3;

job STEER(priority: 15, deadline: 26cs) {
    state start () {
        goto wait(for: 25cs) then goto look(n: 1);
    }

    state look (n: Count) {
        $tests::set_raw(slot: 0, value: n);
        if n == 3 {
            $core::stop(LOW);
            goto $tests::pass;
        }
        goto wait(for: 25cs) then goto look(n: saturate((n + 1) as Count));
    }
}

job LOW(priority: 10) {
    state start () {
        goto wait(for: 25cs) then goto start;
    }
}

state main () {
    $core::start(STEER);
    $core::start(LOW);
    done;
}

// Range analysis with enums, records and options: a comparison with a variant or `None` proves
// nothing, so every arm still runs when it should; a ranged field or payload is known by its
// type; and `clamp` and a ranged `as` write a field through the same tests as a slot. The
// `as` of 500 into `Count` is kept, and fires (03004), leaving 100.
// expect: TESTW0 = 3
// expect: TESTW1 = 7
// expect: TESTW2 = 100
// expect: TESTW3 = 51
// expect-alarm: 03004
enum Phase { Braking, Approach, Terminal, Landed }

type Count = int in 0..100;
type Slot = { n: Count, phase: Phase };

// A job of its own, so that a failed check records its alarm and goes on.
job CHECKS (priority: 10, on_error: OnError::Continue) {
    state start () {
        var s = Slot { n: 0, phase: Phase::Landed };
        $tests::set_raw(slot: 0, value: index(p: s.phase));
        s.n = clamp(big(), lo: 0, hi: 7);
        $tests::set_raw(slot: 1, value: s.n);
        s.n = big() as Count;
        $tests::set_raw(slot: 2, value: s.n);
        let c: Option<Count> = Some(50);
        let next = match c {
            Some(v) => v + 1,
            None => 0,
        };
        $tests::set_raw(slot: 3, value: next);
        done;
    }
}

state main () {
    $core::start(CHECKS);
    done;
}

/// The last variant is the one a niche `None` sits beside.
sub index(p: Phase) -> int {
    return match p {
        Phase::Braking => 0,
        Phase::Approach => 1,
        Phase::Terminal => 2,
        Phase::Landed => 3,
    };
}

sub big() -> int {
    return 500;
}

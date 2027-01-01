// A job's start that waits with wait_until, in a program apart from another job's: the arms of
// row 3's one wait_until read b's captures, so the overlay verifier sees those as live at B's
// start, and the allocator must not give them words A's states use. A counts v up to 6 in P1 and
// selects P2; B reads v into n at its start and adds 1 four times. B's period of 32 cs is the
// least whole one its wakes meet: their worst response is 26659 mct, 637 under it.
// expect: TESTW0 = 10

type R = { a: dp<B14, m>, b: dp<B14, m>, c: dp<B14, m> };
var v: R = R { a: 1.0m, b: 2.0m, c: 3.0m };

job A (priority: 20) {
    state start () {
        goto a(x: v);
    }
}

state a (x: R) {
    v = x;
    if x.a > 5.0m {
        goto $program::select(next: P2);
    }
    goto wait(for: 10cs) then goto a(x: R { a: x.a + 1.0m, b: x.b, c: x.c });
}

job B (priority: 22, period: 32cs) {
    state start () {
        let n = v;
        goto wait_until(time: $clock::now() + 30cs) then goto b(x: n, k: 0);
    }
}

state b (x: R, k: int) {
    if k > 3 {
        $tests::set_raw(slot: 0, value: (x.a as sp<B14, m>) as int);
        goto $tests::pass;
    }
    let y = R { a: x.a + 1.0m, b: x.b, c: x.c };
    goto wait_until(time: $clock::now() + 30cs) then goto b(x: y, k: wrap(k + 1));
}

program P1 (number: 1) { A }
program P2 (number: 2) { B }

state main () {
    goto $program::select(next: P1);
}

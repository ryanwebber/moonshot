// The PIPAs and the CDUs through $pipa and $imu (docs/proposals/hardware.md). The program sets
// the counters itself with @asm, as the hardware's increments would, then reads them back. The
// CDUs count two's complement: 060000 is -0.25 rev, which $imu reads as -0.25 rev.
// expect: TESTW0 = 123
// expect: TESTW1 = -45
// expect: TESTW2 = 7
// expect: TESTW3 = 1
// expect: TESTW4 = 1
// expect: TESTW5 = 1
// expect: TESTW6 = 1

state main () {
    let px: int = 123;
    let py: int = -45;
    let pz: int = 7;
    @asm(effect: repeatable) CA (px);
    @asm(effect: repeatable) TS PIPAX;
    @asm(effect: repeatable) CA (py);
    @asm(effect: repeatable) TS PIPAY;
    @asm(effect: repeatable) CA (pz);
    @asm(effect: repeatable) TS PIPAZ;
    // 0.125 rev, -0.25 rev (two's complement 060000, the ones' complement word for -8191 LSBs),
    // and 0.
    let cx: sp<B-1, rev> = 0.125rev;
    let cy: sp<B-1, rev> = -0.249969482421875rev;
    let cz: sp<B-1, rev> = 0.0rev;
    @asm(effect: repeatable) CA (cx);
    @asm(effect: repeatable) TS CDUX;
    @asm(effect: repeatable) CA (cy);
    @asm(effect: repeatable) TS CDUY;
    @asm(effect: repeatable) CA (cz);
    @asm(effect: repeatable) TS CDUZ;

    let before = $clock::now();
    let r = $pipa::read();
    let after = $clock::now();
    $tests::set_raw(slot: 0, value: r.x);
    $tests::set_raw(slot: 1, value: r.y);
    $tests::set_raw(slot: 2, value: r.z);
    if r.at >= before and r.at <= after {
        $tests::set_raw(slot: 3, value: 1);
    }

    let c = $imu::cdus();
    if c.x == 0.125rev {
        $tests::set_raw(slot: 4, value: 1);
    }
    if c.y == -0.25rev {
        $tests::set_raw(slot: 5, value: 1);
    }
    if c.z == 0.0rev {
        $tests::set_raw(slot: 6, value: 1);
    }
    goto $tests::pass;
}

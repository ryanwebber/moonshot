// Interpretive code's constants go in a bank the interpreter reaches: it takes the first two banks
// of each half of fixed memory (00 and 01, 20 and 21) as erasable, so there a `VXSC` by a
// constant would multiply by an erasable word. Spread, main is the second unit, small enough for
// bank 01.
// pad: RLS = [~1_663_082.72m, 0.0m, ~502_707.3m]
// expect: TESTW0 = 28
const UP: dp<B24, m> = 30.0m;
pad var RLS: vec<dp<B24, m>>;

state main () {
    $tests::set_raw(slot: 0, value: saturate(((unit(RLS) * UP)[0] / 1m) as int));
    done;
}

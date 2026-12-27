// on-error: continue
// expect: TESTW0 = 6
// expect-alarm: 03001 03003 43004
// A check range analysis proves fails every time is a warning, and stays in: under `continue`
// each raises its alarm and goes on with its substitute value (the last register says, with its
// 40000 bit, that more than three were raised).
type High = int in 10000..16000;
type Slot = int in 0..7;
type Nothing = int in 0..0;

state main () [] {
    var h: High = 12000;
    var zero: Nothing = 0;
    let sum: int = h + h;
    let quotient: int = (h / zero) as int;
    let scaled: sp<B3> = h as sp<B3>;
    let slot: Slot = h as Slot;
    $tests::set_raw(slot: 0, value: wrap(sum + slot));
    done;
}

// A request waits for what runs when it comes, then every higher interrupt: LONG's 126 ms run
// in T3RUPT, which is above T4RUPT, holds T4RUPT past its 12 cs `late:` (runtime/interface.moon),
// where SYNCT4 would wrap TIME4. T3RUPT itself, with only T5RUPT above it, is on time.
// expect-error: 5:1 error[E1011]: T4RUPT can be taken up to 131.6 ms after its request, over its `late:` of 12 cs by 11.6 ms
task LONG (every: 100cs) {
    sub run () {
        for i in 1..580 {
            $tests::set_raw(slot: 0, value: i);
        }
    }
}

program P1(number: 1) { LONG }

state main () {
    $core::arm(LONG, at: $clock::now() + 1cs);
    goto $program::select(next: P1);
}

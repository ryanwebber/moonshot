// $rcs's isolation valves (docs/proposals/hardware.md 7). Channel 32 closes other valves every
// 40 cs, and the job reads them 20 cs into each with `open` and fires all of + and then all of -
// with `fire_axes`: all open, each valve alone, valves 1 and 6, and all closed. programs.rs
// `rcs_fires_only_the_jets_the_valves_leave` checks each channel 5 and 6 word against
// harness::world's valve table, which the world fires by; the header checks the last, all off.
// input: 40cs 32 77776
// input: 80cs 32 77775
// input: 120cs 32 77773
// input: 160cs 32 77767
// input: 200cs 32 77757
// input: 240cs 32 77737
// input: 280cs 32 77677
// input: 320cs 32 77577
// input: 360cs 32 77736
// input: 400cs 32 77400
// expect-channel: 5 377 0
// expect-channel: 6 377 0

type Step = int in 0 .. 10;

job JETS (priority: 20) {
    state start () {
        goto wait_until(time: 20cs) then goto look(n: 0);
    }

    state look (n: Step) {
        let jets = $rcs::open();
        $rcs::fire_axes(jets: jets, p: $rcs::Torque::Plus, u: $rcs::Torque::Plus, v: $rcs::Torque::Plus);
        $rcs::fire_axes(jets: jets, p: $rcs::Torque::Minus, u: $rcs::Torque::Minus, v: $rcs::Torque::Minus);
        if n == 10 {
            $rcs::off();
            goto $tests::pass;
        }
        goto wait(for: 40cs) then goto look(n: saturate((n + 1) as Step));
    }
}

program P66 (number: 66) { JETS }

state main () {
    goto $program::select(next: P66);
}

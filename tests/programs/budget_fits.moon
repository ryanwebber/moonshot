// Budgets that hold: READ_RADAR's run is about 790 mct, under its 10 ms (853⅓ mct), and the
// state and the sub fit theirs. A budget counts in thirds of an MCT, so `~` rounds 8.5mct down to 8⅓, over the empty sub's 8.
// expect: TESTW0 = 3
type Rate = int in -500 .. 500;
type Count = int in 0 .. 100;

var altitude_rate: Rate = 0;      // READ_RADAR's
var commanded: Rate = 0;          // ROD_GUIDANCE's
var holds: Count = 0;             // ROD_GUIDANCE's

task READ_RADAR (every: 10cs) {
    @budget(10ms)
    sub run() {
        altitude_rate = saturate((altitude_rate - 1) as Rate);
    }
}

@budget(~8.5mct)
sub nothing() {}

@budget(1cs)
sub plus_two(r: Rate) -> Rate {
    return saturate((r + 2) as Rate);
}

job ROD_GUIDANCE (priority: 22) {
    state start () {
        goto hold();
    }
    @budget(2cs)
    state hold () {
        commanded = plus_two(r: altitude_rate);
        holds = saturate((holds + 1) as Count);
        nothing();
        if holds == 3 {
            $core::disarm(READ_RADAR);
            $tests::set_raw(slot: 0, value: 3);
            done;
        }
        goto wait(for: 20cs) then goto hold;
    }
}

program P66 (number: 66) { ROD_GUIDANCE, READ_RADAR }

state main () {
    goto $program::select(next: P66);
}

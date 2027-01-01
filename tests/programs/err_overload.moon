// A program whose worst case is over its load limit doesn't compile, and the error says by how
// much. POLL wakes every 1 cs and runs a long body each time.
// expect-error: 15:1 error[E1006]: program P1's load is 283.9%, over its load_limit of 80% by 203.9%
type Count = int in 0 .. 100;

job POLL(priority: 12) {
    state start () {
        for i in 1..30 {
            $tests::set_raw(slot: 0, value: i);
        }
        goto wait(for: 1cs) then goto start;
    }
}

program P1(number: 1, load_limit: 80) { POLL }

state main () {
    goto $program::select(next: P1);
}

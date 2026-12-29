// An output has one writer in each program: WORK and TRIM, both in P1, command the engine. SAFING
// commands it too, in SAFE, which lists neither.
// expect-error: error[E0905]: the engine (`$dps::engine_on` and `engine_off`) is commanded by both `WORK` and `TRIM`, which `P1` lists
job WORK(priority: 10) {
    state start () {
        $dps::engine_on();
        done;
    }
}

job TRIM(priority: 12) {
    state start () {
        $dps::engine_off();
        done;
    }
}

job SAFING(priority: 30) {
    state start () {
        $dps::engine_off();
        goto $program::select(next: P00);
    }
}

program P1(number: 1, abort: SAFE) { WORK, TRIM }

program SAFE(number: 70) { SAFING }

state main () {
    goto $program::select(next: P1);
}

// Pinball runs a V37 at most once each 30 s after any select: main's select of P2 at 10 s starts
// the gap again, so the V37 keyed at once waits to 40 s, not the fresh start's 30 s. WATCH, P2's,
// marks 35 s, which it reaches only if the V37 hasn't yet selected P63 and stopped it. BRAKING
// waits 2 s for PROG to show 63.
// keys: V37E63E
// max-time: 45s
// expect-dsky: PROG 63
// expect-lights: none
// expect: TESTW0 = 63
// expect: TESTW1 = 1

sub noun(number: $dsky::NounNumber) -> bool {
    return $dsky::standard(number: number);
}

sub load(number: $dsky::NounNumber) -> bool {
    return false;
}

sub verb(number: $dsky::VerbNumber) -> bool {
    return false;
}

state change_program (number: $dsky::ProgramNumber) {
    if number == 63 {
        goto $program::select(next: P63);
    }
    $dsky::oper_err();
    done;
}

job BRAKING (priority: 25) {
    state start () {
        $tests::set_raw(slot: 0, value: 63);
        goto wait(for: 2s) then goto shown;
    }
    state shown () {
        done;
    }
}

job WATCH (priority: 20) {
    state start () {
        goto wait(for: 25s) then goto marked;
    }
    state marked () {
        $tests::set_raw(slot: 1, value: 1);
        goto wait(for: 20s) then goto late;
    }
    state late () {
        goto $tests::fail(code: 1);
    }
}

program P2 (number: 2) { WATCH }
program P63 (number: 63) { BRAKING }

state main () {
    goto wait(for: 10s) then goto select;
}

state select () {
    goto $program::select(next: P2);
}

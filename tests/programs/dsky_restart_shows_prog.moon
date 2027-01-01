// A restart after a select keeps the program, and PROG shows it again: the restart blanks the
// display, and leaves V37's gap below +0, as a select does (MODSET), so pinball's next tick shows
// MODREG.
// max-time: 8s
// restart-at: BRAKING.shown.entry, hit 1
// expect-dsky: PROG 63
// expect: TESTW0 = 63

job BRAKING (priority: 25) {
    state start () {
        goto wait(for: 2s) then goto shown;
    }

    state shown () {
        $tests::set_raw(slot: 0, value: 63);
        goto wait(for: 2s) then goto finish;
    }

    state finish () {
        goto $tests::pass;
    }
}

program P63 (number: 63) { BRAKING }

state main () {
    goto $program::select(next: P63);
}

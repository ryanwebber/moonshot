// A job only selects start and only a V37 stops starts at least V37's gap apart, less a walk:
// the load check counts one start of HELD in a window under 30 s. GO selects P2 at 1 s, which
// starts HELD; the V37 01 keyed at once stops it, but only past the gap from that select, near
// 31 s; GO, started again, selects P2 at once, and HELD's second start is 30 s after its first.
// keys: V37E01E
// max-time: 45s
// expect: TESTW0 = 2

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
    if number == 1 {
        goto $program::select(next: P1);
    }
    $dsky::oper_err();
    done;
}

job GO (priority: 20) {
    state start () {
        goto wait(for: 1s) then goto select;
    }
    state select () {
        goto $program::select(next: P2);
    }
}

type Starts = int in 0 .. 1;
var starts: Starts = 0;     // HELD's
var first: time = 0cs;      // HELD's: its first start

job HELD (priority: 25) {
    state start () {
        let now = $clock::now();
        if starts == 0 {
            starts = 1;
            first = now;
            $tests::set_raw(slot: 0, value: 1);
            goto watch();
        }
        $tests::set_raw(slot: 0, value: 2);
        if now < first + 30s {
            goto $tests::fail(code: 1);
        }
        goto $tests::pass;
    }
}

state watch () {
    goto wait(for: 50cs) then goto watch();
}

program P1 (number: 1) { GO }
program P2 (number: 2) { HELD }

state main () {
    goto $program::select(next: P1);
}

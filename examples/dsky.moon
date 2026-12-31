// keys: V05N09E V21N09E 0E R V37E63E V21N60E +00500E V06N60E
// expect-dsky: PROG 63
// expect-dsky: VERB 06
// expect-dsky: NOUN 60
// expect-dsky: R1 +00500
// expect-dsky: R2 blank
// expect-dsky: R3 blank
// expect-lamps: none
// expect-lights: none
//
// The DSKY: the crew's keys reach the runtime's pinball, Luminary's, which works the display, and
// the program answers for its nouns, its extended verbs and V37 through four hooks. Here the
// program raises an alarm, and the crew reads it, clears it, starts P63 and sets its altitude:
//
// - `V05N09E` shows noun 09, the alarm codes (`FAILREG`), in octal: R1 the first, R2 the
//   second and R3 the latest, of more than two; here R1 holds 04105. The alarm lit the PROG lamp.
// - `V21N09E` asks for R1 of noun 09, flashing VERB and NOUN; `0E` loads it, so the first code is
//   gone, and the flashing stops. `R` (RSET) turns the PROG lamp off.
// - `V37E63E` asks `change_program` for P63, which selects it: PROG shows 63, and P63's job runs.
// - `V21N60E +00500E` loads R1 of noun 60, which `load` keeps as the altitude, and `V06N60E`
//   shows it through `noun`. A decimal load is a sign and all five digits.
//
// Pinball's verbs are display (V01-V06), monitor (V11-V16: the display again each second), load
// (V21-V25), V32-V34 (recycle, proceed, terminate), V35, the lights test, and V37. A program that
// defines one of `noun`, `load`, `verb` and `change_program` defines all four, with these
// signatures (E0137); one that defines none gets the defaults, <stdlib>/dsky_hooks.moon. A hook
// that says no lights OPR ERR. `$dsky::standard` shows the runtime's nouns, 09 and 36 (the
// clock: `V16N36E` shows it running). The test header's `keys:` presses the keys, one every
// 0.1 s, and `expect-dsky:`, `expect-lamps:` and `expect-lights:` check what the DSKY shows at
// the end (docs/testing.md).

type Altitude = dp<B28> in -99999 .. 99999;

var altitude: Altitude = 0;

// V06 N60 and V16 N60 show the altitude in R1; any other noun is the runtime's, or OPR ERR.
sub noun(number: $dsky::NounNumber) -> bool {
    if number == 60 {
        $dsky::set(register: 1, value: Some(altitude));
        $dsky::set(register: 2, value: None);
        $dsky::set(register: 3, value: None);
        return true;
    }
    return $dsky::standard(number: number);
}

// V21 N60 keys the altitude; noun 60 has nothing else to load.
sub load(number: $dsky::NounNumber) -> bool {
    if number != 60 {
        return false;
    }
    match $dsky::keyed(register: 1) {
        Some(v) => { altitude = v; }
        None => {}
    }
    return true;
}

// V58 zeroes the altitude; any other extended verb is refused.
sub verb(number: $dsky::VerbNumber) -> bool {
    if number == 58 {
        altitude = 0;
        return true;
    }
    return false;
}

// V37: P63 is the only program the crew can choose.
state change_program (number: $dsky::ProgramNumber) {
    if number == 63 {
        goto $program::select(next: P63);
    }
    $dsky::oper_err();
    done;
}

job BRAKING (priority: 25) {
    state start () {
        done;
    }
}

program P63 (number: 63) { BRAKING }

state main () {
    alarm(0o4105);
    goto wait(for: 6s) then goto finish;
}

state finish () {
    goto $tests::pass;
}

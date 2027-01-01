// keys: V05N09E V21N09E 0E R V37E63E
// keys: at 33s +00500E P
// max-time: 45s
// expect-dsky: PROG 63
// expect-dsky: VERB 06
// expect-dsky: NOUN 61
// expect-dsky: R1 +00500
// expect-dsky: R2 blank
// expect-dsky: R3 blank
// expect-lamps: none
// expect-lights: none
//
// The DSKY: the crew's keys reach the runtime's pinball, Luminary's, which works the display, and
// the program answers for its nouns, its extended verbs and V37 through four hooks. Here the
// program raises an alarm, and the crew reads it, clears it and starts P63, which asks
// for its target:
//
// - `V05N09E` shows noun 09, the alarm codes (`FAILREG`), in octal: R1 the first, R2 the
//   second and R3 the latest, of more than two; here R1 holds 04105. The alarm lit the PROG lamp.
// - `V21N09E` asks for R1 of noun 09, flashing VERB and NOUN; `0E` loads it, so the first code is
//   gone, and the flashing stops. `R` (RSET) turns the PROG lamp off.
// - `V37E63E` asks `change_program` for P63. Pinball runs a V37 at most once each 30 s from the
//   start or any select, so this one waits out the fresh start's 30 s, its verb and noun held on
//   the DSKY. Then it selects P63: PROG shows 63, and P63's job, BRAKING, asks the crew for its
//   target: `$dsky::flash` flashes V21 N61, and BRAKING sleeps until the crew answers. At 33 s the
//   crew keys `+00500E`, which loads R1, the answer: the flash exits `entered` with what
//   was keyed (a decimal load is a sign and all five digits). The load hook isn't called.
// - BRAKING flashes V06 N61, the target through `noun`, for the crew to confirm: `P`, the PRO key
//   (channel 32 bit 14, which pinball takes as V33, proceed), exits `proceeded`, and BRAKING
//   shows it without flashing (`$dsky::display`). V34 (terminate) would exit `terminated`.
//
// Pinball's verbs are display (V01-V06), monitor (V11-V16: the display again each second), load
// (V21-V25), V32-V34 (recycle, proceed, terminate), V35, the lights test, and V37; a load the crew
// keys themselves, V21N60E +00500E, goes to `load`. A program that defines one of `noun`, `load`,
// `verb` and `change_program` defines all four, with these signatures (E0137); one that defines
// none gets the defaults, <stdlib>/dsky_hooks.moon. A hook that says no lights OPR ERR.
// `$dsky::standard` shows the runtime's nouns, 09 and 36 (the clock: `V16N36E` shows it running).
// Pinball takes 8 keys at once, then one each 108 cs, and queues 16 past that. The test header's
// `keys:` presses the keys, one every 0.2 s (`at 33s` from then on), and `expect-dsky:`,
// `expect-lamps:` and `expect-lights:` check what the DSKY shows at
// the end (docs/testing.md).

type Altitude = dp<B28> in -99999 .. 99999;

var altitude: Altitude = 0;
// What BRAKING asks the crew for: its own, as `altitude` is the load hook's.
var target: Altitude = 0;

// V06 N60 and V16 N60 show the altitude in R1, N61 the target; any other noun is the runtime's,
// or OPR ERR.
sub noun(number: $dsky::NounNumber) -> bool {
    if number == 60 {
        $dsky::set(register: 1, value: Some(altitude));
        $dsky::set(register: 2, value: None);
        $dsky::set(register: 3, value: None);
        return true;
    }
    if number == 61 {
        $dsky::set(register: 1, value: Some(target));
        $dsky::set(register: 2, value: None);
        $dsky::set(register: 3, value: None);
        return true;
    }
    return $dsky::standard(number: number);
}

// V21 N60 keys the altitude; noun 60 has nothing else to load. N61 is BRAKING's to ask for.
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
        goto $dsky::flash(verb: 21, noun: 61) then {
            entered(r1, r2, r3) => {
                match r1 {
                    Some(v) => { target = v; }
                    None => {}
                }
                goto confirm;
            },
            proceeded => { goto confirm; },
            terminated => { done; },
        }
    }

    state confirm () {
        goto $dsky::flash(verb: 6, noun: 61) then {
            proceeded => {
                $dsky::display(verb: 6, noun: 61);
                done;
            },
            terminated => { done; },
            entered(r1, r2, r3) => { done; },
        }
    }
}

program P63 (number: 63) { BRAKING }

state main () {
    alarm(0o4105);
    goto wait(for: 40s) then goto finish;
}

state finish () {
    goto $tests::pass;
}

// The DSKY, as a program's `noun`, `load`, `verb` and `change_program` see it (docs/proposals/
// dsky.md, sections 3 and 4). The DSKY job (<stdlib>/job.moon) calls them; pinball, in the
// runtime, does the rest.

// What a register shows: five decimal digits and a sign.
type Digits = dp<B28> in -99999 .. 99999;
type Register = int in 1 .. 3;
type NounNumber = int in 0 .. 99;
type VerbNumber = int in 0 .. 99;
type ProgramNumber = int in 0 .. 99;

// Each of pinball's calls takes +0 in A (runtime/pinball/pinball.agc), which `zero` holds.

// In `noun`: what `register` shows, or blank.
sub set(register: Register, value: Option<Digits>) {
    var zero: int = 0;
    @asm(effect: repeatable) CA (register);
    @asm(effect: repeatable) TS PINARG;
    match value {
        Some(v) => {
            @asm(effect: repeatable) DCA (v);
            @asm(effect: repeatable) DXCH PINVAL;
            @asm(effect: repeatable) CA (zero);
            @asm(effect: repeatable) TC PINSETD;
        }
        None => {
            @asm(effect: repeatable) CA (zero);
            @asm(effect: repeatable) TC PINBLANK;
        }
    }
}

// In `noun`: `register` shows the low 15 bits of `value` in octal.
sub set_octal(register: Register, value: int) {
    var zero: int = 0;
    @asm(effect: repeatable) CA (register);
    @asm(effect: repeatable) TS PINARG;
    @asm(effect: repeatable) CA (value);
    @asm(effect: repeatable) TS PINVAL;
    @asm(effect: repeatable) CA (zero);
    @asm(effect: repeatable) TC PINSETO;
}

// In `load`: what the crew keyed into `register`, or `None` if the load verb didn't ask for it.
sub keyed(register: Register) -> Option<Digits> {
    var value: Digits = 0;
    var asked: int = 0;
    @asm(effect: repeatable) CA (register);
    @asm(effect: repeatable) TS PINARG;
    @asm(effect: repeatable) CA (asked);
    @asm(effect: repeatable) TC PINKEYED;
    @asm(effect: repeatable) DXCH (value);
    @asm(effect: repeatable) CA PINARG;
    @asm(effect: repeatable) TS (asked);
    if asked == 0 {
        return None;
    }
    return Some(value);
}

// In `noun`: the runtime's nouns, N09 (the alarm codes, octal) and N36 (the clock: hours, minutes,
// centiseconds). false for any other.
sub standard(number: NounNumber) -> bool {
    var found: int = 0;
    @asm(effect: repeatable) CA (number);
    @asm(effect: repeatable) TS PINARG;
    @asm(effect: repeatable) CA (found);
    @asm(effect: repeatable) TC PINSTD;
    @asm(effect: repeatable) TS (found);
    return found != 0;
}

// Lights OPR ERR.
sub oper_err() {
    var zero: int = 0;
    @asm(effect: repeatable) CA (zero);
    @asm(effect: repeatable) TC OPERERR;
}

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

// Shows `verb` and `noun` without flashing, as if the crew keyed them: a display verb's noun goes
// to `noun`, V16 starts a monitor (Luminary's NVSUB). The DSKY job shows it, after what is due
// before it; while a flash is up it is dropped, so that the crew sees the question.
sub display(verb: VerbNumber, noun: NounNumber) {
    var zero: int = 0;
    @asm(effect: repeatable) CA (verb);
    @asm(effect: repeatable) TS PINARG;
    @asm(effect: repeatable) CA (noun);
    @asm(effect: repeatable) TS PINVAL;
    @asm(effect: repeatable) CA (zero);
    @asm(effect: repeatable) TC PINDISP;
}

// Asks the crew (docs/proposals/dsky.md, section 5): flashes `verb` and `noun` and sleeps until
// they answer. V33 proceeds, V34 terminates; ENTER on a load verb's data, V32 or a please verb
// (V50-V54, V97, V99) is entered, with what the load verb asked for of each register. One
// question at a time: a flash while another is up is alarm 01502, and the program aborts. A
// restart while the crew answers asks again.
state flash (verb: VerbNumber, noun: NounNumber)
exits { proceeded, terminated, entered(r1: Option<Digits>, r2: Option<Digits>, r3: Option<Digits>,), } {
    var zero: int = 0;
    var answer: int = 0;
    @asm(effect: repeatable) CA (verb);
    @asm(effect: repeatable) TS PINARG;
    @asm(effect: repeatable) CA (noun);
    @asm(effect: repeatable) TS PINVAL;
    @asm(effect: repeatable) CA (zero);
    @asm(effect: repeatable) TC PINFLASH;
    @asm(effect: repeatable) TS (answer);
    if answer == 0 {
        goto abort(alarm: 0o1502);
    }
    @asm(effect: repeatable) TC JOBSLEEP;
    @asm(effect: repeatable) CA (zero);
    @asm(effect: repeatable) TC PINANSR;
    @asm(effect: repeatable) TS (answer);
    if answer == 1 {
        exit proceeded;
    }
    if answer == 2 {
        exit terminated;
    }
    exit entered(r1: keyed(register: 1), r2: keyed(register: 2), r3: keyed(register: 3));
}

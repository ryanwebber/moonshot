//! The symbols of a compiled program that the compiler, the harness, the CLI or a program's `@asm`
//! refer to: the runtime's (`runtime/`, docs/runtime.md), which are the labels in
//! `runtime/interface.moon` and a few more, and the few that the compiler's program template
//! defines.

use std::fmt;

/// A symbol a compiled program has. `@asm` may name these and nothing else.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Symbol {
    /// The power-up and restart entry point at 04000.
    Gojam,
    /// Where a finished program goes: an idle loop the harness stops at, which the scheduler's
    /// idle loop enters once no job and no task is left. The program defines it.
    Exit,
    /// An erasable word set aside for tests: programs store the value they check there. The
    /// program defines it.
    Assrtval,
    /// Makes the two words of a double-length value in A and L agree in sign, keeping the value
    /// (Luminary's `ALSIGNAG`). The program defines it.
    Agree,
    /// Luminary's single-precision sine: the sine of the angle in A, scaled at π, an `sp<B0>` in
    /// A. It keeps its state in `TEMK` and `SQ`, so the caller holds `INHINT`. The program defines
    /// it, when it calls it.
    Spsin,
    /// The cosine, `SPSIN` of the angle plus a quarter revolution. The program defines it.
    Spcos,
    /// Makes the words of each of MPAC's three `dp`s, a vector, agree in sign: an interpretive
    /// `RTB`'s routine, which returns to the interpreter. The program defines it.
    Vagree,
    /// Replaces the double-length value in A and L with the largest one of its sign, in both A
    /// and L: the saturated result of a check. The sign is A's, or L's when A is ±0, and + for
    /// zero. The program defines it.
    Limit,
    /// Three erasable words of alarm and failed-check codes: the first, the second, the latest.
    Failreg,
    /// `$clock::now`.
    Clocknow,
    /// `alarm`.
    Alarm,
    /// `$dps::engine_on` and `$dps::engine_off`.
    Engineon,
    Enginoff,
    /// `$dps::set_thrust`: the throttle command in pulses, in A, staged as docs/proposals/hardware.md
    /// 2 says, under `INHINT`.
    Setthrst,
    /// `$rcs::fire` and `$rcs::off`: the RCS jets, the channel 5 word in A and the channel 6 word in L,
    /// written whole (docs/proposals/hardware.md 5.1).
    Setjets,
    /// `$dps::trim`: the trim gimbal drive, channel 12 bits 9-12 in A; the channel's other bits stay.
    Settrim,
    /// Channels 31 and 32 as they are now, in A: the ATT HOLD discrete and the RHC (`$lm::att_hold`,
    /// `$lm::rhc`), and the jets' isolation valves (`$rcs::open`). Their logic is inverted.
    Read31,
    Read32,
    /// Channel 4, LOSCALAR, as it is now, in A: the scaler, counting at 3200 Hz, whose low five
    /// bits say how far into its cs the mission clock is (`$pipa::read`).
    Readscal,
    /// The hardware the stdlib's modules read with `@asm` (docs/proposals/hardware.md): the
    /// mission clock's high word, the CDUs, the PIPAs, and the ROD switch's running total, which
    /// the runtime's MARKRUPT counts.
    Time2,
    Cdux,
    Cduy,
    Cduz,
    Pipax,
    Pipay,
    Pipaz,
    Rodcount,
    /// The throttle counter, which yaAGC drains only in a harness world (`harness::world`).
    Thrust,
    /// The landing radar (`$lr`, runtime/hardware.agc): `LRREQ` asks for the beam whose select
    /// code, with the activity bit, is in A, under `INHINT`, and returns +0 if a reading is in
    /// flight; `LRANT` returns channel 33 now, whose bits 6 and 7 `$lr` reads the antenna's position from; `LRMOVE` commands it,
    /// +0 or `BIT13` in A, under `INHINT`.
    Lrreq,
    Lrant,
    Lrmove,
    /// The last reading RADAREAD stored: `LRSTAT` 1 when one is in, +0 none; channel 33 at the
    /// request; the reading's count, select code, channel 33, clock and CDUs.
    Lrstat,
    Lrreq33,
    Lrcount,
    Lrsel,
    Lr33,
    Lrtime,
    Lrcdux,
    Lrcduy,
    Lrcduz,
    /// The FDAI error needles (`$fdai`, runtime/hardware.agc): `NEEDSET`, which is `SETTRIM`, keeps the bits
    /// of channel 12 in A and sets those in L, so it clears and sets bit 6, which enables the CDU
    /// error counters; `NEEDBIT` returns bit 6 in A; and `NEEDGO` drives the commands in `CDUXCMD`-`CDUZCMD` out to the
    /// counters (channel 14 bits 13-15).
    Needset,
    Needbit,
    Needgo,
    /// The CDU error counters' commands, which `$fdai` adds to and `NEEDGO` drives.
    Cduxcmd,
    Cduycmd,
    Cduzcmd,
    /// The journaled save, `$runtime::save`, which runs a save routine (docs/runtime.md, the
    /// scheduler).
    Save,
    /// Where a save routine ends, `TCF SWRETURN`.
    Swreturn,
    /// The running job's test of its own resume word, before and after a save, under `INHINT`.
    Ownword,
    /// After an `exit`'s save, under `INHINT`: allows interrupts and goes to the restart point the
    /// save committed, as a restart would, `TCF RESUMEGO`.
    Resumego,
    /// The scheduler's yield, `CHANG1`: the job gives way to one of higher priority, after
    /// `CCS NEWJOB`.
    Chang1,
    /// The erasable word the scheduler sets when a job of higher priority is ready.
    Newjob,
    /// Sleeps the running job until the due time in A and L, a `time`, against the mission clock:
    /// what a wait does.
    Sleepjob,
    /// Sleeps the running job until a `JOBWAKE` of its row: what `$dsky::flash` does while the
    /// crew answers.
    Jobsleep,
    /// A save routine's requests (docs/runtime.md, the scheduler): `JOBSTART` puts the job of
    /// the row after the call at its start unless it's running already, `JOBSTOP` ends it.
    Jobstart,
    Jobstop,
    /// A save routine's requests of tasks (runtime/sched/timers.agc), the task's row after the
    /// call: `TASKARM` arms its entry for the due time in A and L unless it's armed already,
    /// `TASKDSRM` disarms it. `TASKAGN`, with no row, is a periodic task's own end save: the
    /// running task's entry gets the due time in A and L.
    Taskarm,
    Taskagn,
    Taskdsrm,
    /// In a periodic task: the running task's due time plus the period in A and L, as many times
    /// as it takes to be after now, into `TASKNXT`, which its end save gives `TASKAGN`.
    Tasknext,
    Tasknxt,
    /// The running job is done: its resume word 0.
    Endofjob,
    /// Pinball's work in the DSKY job (runtime/pinball/pinball.agc): runs the oldest that's due,
    /// the lights test's end, the monitor's display or a queued key, or ends the job when none is.
    /// Each of pinball's calls, this one too, is entered with +0 in A.
    Pinjkey,
    /// The display key's answer: the noun is the program's (`PINSHOW`), or it isn't (`PINNOSHW`), which
    /// is pinball's OPR ERR.
    Pinshow,
    Pinnoshw,
    /// A register of the program's noun shown: in decimal, the value in `PINVAL` (`PINSETD`), in
    /// octal, the value in its first word (`PINSETO`), or blank (`PINBLANK`); the register (1-3)
    /// in `PINARG`.
    Pinsetd,
    Pinseto,
    Pinblank,
    /// The word keyed for register `PINARG` of a load, in A and L, and in `PINARG` whether the verb
    /// asked for it.
    Pinkeyed,
    /// Whether the noun in `PINARG` is one of the runtime's own (N09, N36), which it then shows.
    Pinstd,
    /// The OPR ERR light.
    Opererr,
    /// A job's verb (`PINARG`) and noun (`PINVAL`) for the DSKY job to flash (`PINFLASH`), or to
    /// show (`PINDISP`). `PINFLASH` returns +0 when a flash is up already, and 1 when the job is to
    /// sleep (`JOBSLEEP`) until the crew answers; `PINANSR` then returns the answer: 1 proceed,
    /// 2 terminate, 3 entered.
    Pinflash,
    Pindisp,
    Pinansr,
    /// What pinball's calls take and give besides A and L (`MPAC`).
    Pinarg,
    /// The value a register of the program's noun is set to, two words (`MPAC +1`).
    Pinval,
    /// The end of a task, after its end save: T3RUPT goes on to the next entry that's due.
    Taskover,
    /// The end of a task with no end save: its entry disarmed, then `TASKOVER`.
    Taskend,
    /// The end of the T5 task, after its end save: T5RUPT ends.
    T5over,
    Poodoo,
    /// `goto restart`: records the code after the call, then restarts the computer.
    Bailout,
    Chkfail,
    /// The two halves of `goto abort` (runtime/abort.agc): the staging of what `FAILREG` will
    /// hold with the code after the call; and the whole-program abort, which a restart finishes,
    /// recording the staged code once.
    Abtstage,
    Abtgo,
    /// Selects the program of the row in A (runtime/sched/select.agc): a job's save routine's
    /// select.
    Selectp,
    /// `SELECTP` in a task's end save, where it steps two rows, not one: its own name so that its
    /// cost can be the larger.
    Selectt,
    Testend,
    /// Luminary's interpreter, `TC INTPRET`: runs the interpretive code after the call up to its
    /// `EXIT`, then the basic code after that.
    Intpret,
    /// The interpreter's overflow indicator: nonzero after an op whose result didn't fit (a
    /// `DDV` quotient). Nothing clears it but the code that reads it.
    Ovfind,
    /// The fixed-bank register. `DXCH FBANK` is a transfer to another bank (`DTCF`): A and L,
    /// a bank and an address in its window, go to FBANK and Z, and the old ones come back in
    /// A and L.
    Fbank,
    /// A task's end save, inline in its `run` (docs/runtime.md, the scheduler): the interrupt
    /// context's save-pending word `JSAVE` (`JSAVE +0`, the program's) holds the routine's CADR
    /// while it runs, with the EBANK in `SAVEB`; `SVREDO` is +0 but while `REDOSAVS` redoes the
    /// routine, when its end goes back by `SWRETURN`. Only the compiler's end save names them.
    Jsave,
    Saveb,
    Svredo,
    /// The erasable-bank register.
    Ebank,
}

/// Whether a symbol names code (for `TC`) or an erasable word (for `XCH`, `CA`, …).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SymbolKind {
    Code,
    Erasable,
}

impl Symbol {
    pub const ALL: [Symbol; 94] = [
        Symbol::Gojam,
        Symbol::Exit,
        Symbol::Assrtval,
        Symbol::Agree,
        Symbol::Vagree,
        Symbol::Spsin,
        Symbol::Spcos,
        Symbol::Limit,
        Symbol::Failreg,
        Symbol::Clocknow,
        Symbol::Alarm,
        Symbol::Engineon,
        Symbol::Enginoff,
        Symbol::Setthrst,
        Symbol::Setjets,
        Symbol::Settrim,
        Symbol::Read31,
        Symbol::Read32,
        Symbol::Readscal,
        Symbol::Time2,
        Symbol::Cdux,
        Symbol::Cduy,
        Symbol::Cduz,
        Symbol::Pipax,
        Symbol::Pipay,
        Symbol::Pipaz,
        Symbol::Rodcount,
        Symbol::Thrust,
        Symbol::Lrreq,
        Symbol::Lrant,
        Symbol::Lrmove,
        Symbol::Lrstat,
        Symbol::Lrcount,
        Symbol::Lrsel,
        Symbol::Lrreq33,
        Symbol::Lr33,
        Symbol::Lrtime,
        Symbol::Lrcdux,
        Symbol::Lrcduy,
        Symbol::Lrcduz,
        Symbol::Needset,
        Symbol::Needbit,
        Symbol::Needgo,
        Symbol::Cduxcmd,
        Symbol::Cduycmd,
        Symbol::Cduzcmd,
        Symbol::Save,
        Symbol::Swreturn,
        Symbol::Ownword,
        Symbol::Resumego,
        Symbol::Chang1,
        Symbol::Newjob,
        Symbol::Sleepjob,
        Symbol::Jobsleep,
        Symbol::Jobstart,
        Symbol::Jobstop,
        Symbol::Taskarm,
        Symbol::Taskagn,
        Symbol::Taskdsrm,
        Symbol::Tasknext,
        Symbol::Tasknxt,
        Symbol::Endofjob,
        Symbol::Pinjkey,
        Symbol::Pinshow,
        Symbol::Pinnoshw,
        Symbol::Pinsetd,
        Symbol::Pinseto,
        Symbol::Pinblank,
        Symbol::Pinkeyed,
        Symbol::Pinstd,
        Symbol::Opererr,
        Symbol::Pinflash,
        Symbol::Pindisp,
        Symbol::Pinansr,
        Symbol::Pinarg,
        Symbol::Pinval,
        Symbol::Taskover,
        Symbol::Taskend,
        Symbol::T5over,
        Symbol::Poodoo,
        Symbol::Bailout,
        Symbol::Chkfail,
        Symbol::Abtstage,
        Symbol::Abtgo,
        Symbol::Selectp,
        Symbol::Selectt,
        Symbol::Testend,
        Symbol::Intpret,
        Symbol::Ovfind,
        Symbol::Fbank,
        Symbol::Jsave,
        Symbol::Saveb,
        Symbol::Svredo,
        Symbol::Ebank,
    ];

    /// The name in the assembly.
    #[must_use]
    pub const fn name(self) -> &'static str {
        match self {
            Symbol::Gojam => "GOJAM",
            Symbol::Exit => "EXIT",
            Symbol::Assrtval => "ASSRTVAL",
            Symbol::Agree => "AGREE",
            Symbol::Vagree => "VAGREE",
            Symbol::Spsin => "SPSIN",
            Symbol::Spcos => "SPCOS",
            Symbol::Limit => "LIMIT",
            Symbol::Failreg => "FAILREG",
            Symbol::Clocknow => "CLOCKNOW",
            Symbol::Alarm => "ALARM",
            Symbol::Engineon => "ENGINEON",
            Symbol::Enginoff => "ENGINOFF",
            Symbol::Setthrst => "SETTHRST",
            Symbol::Setjets => "SETJETS",
            Symbol::Settrim => "SETTRIM",
            Symbol::Read31 => "READ31",
            Symbol::Read32 => "READ32",
            Symbol::Readscal => "READSCAL",
            Symbol::Time2 => "TIME2",
            Symbol::Cdux => "CDUX",
            Symbol::Cduy => "CDUY",
            Symbol::Cduz => "CDUZ",
            Symbol::Pipax => "PIPAX",
            Symbol::Pipay => "PIPAY",
            Symbol::Pipaz => "PIPAZ",
            Symbol::Rodcount => "RODCOUNT",
            Symbol::Thrust => "THRUST",
            Symbol::Lrreq => "LRREQ",
            Symbol::Lrant => "LRANT",
            Symbol::Lrmove => "LRMOVE",
            Symbol::Needset => "NEEDSET",
            Symbol::Needbit => "NEEDBIT",
            Symbol::Needgo => "NEEDGO",
            Symbol::Cduxcmd => "CDUXCMD",
            Symbol::Cduycmd => "CDUYCMD",
            Symbol::Cduzcmd => "CDUZCMD",
            Symbol::Lrstat => "LRSTAT",
            Symbol::Lrcount => "LRCOUNT",
            Symbol::Lrsel => "LRSEL",
            Symbol::Lrreq33 => "LRREQ33",
            Symbol::Lr33 => "LR33",
            Symbol::Lrtime => "LRTIME",
            Symbol::Lrcdux => "LRCDUX",
            Symbol::Lrcduy => "LRCDUY",
            Symbol::Lrcduz => "LRCDUZ",
            Symbol::Save => "SAVE",
            Symbol::Swreturn => "SWRETURN",
            Symbol::Ownword => "OWNWORD",
            Symbol::Resumego => "RESUMEGO",
            Symbol::Chang1 => "CHANG1",
            Symbol::Newjob => "NEWJOB",
            Symbol::Sleepjob => "SLEEPJOB",
            Symbol::Jobsleep => "JOBSLEEP",
            Symbol::Jobstart => "JOBSTART",
            Symbol::Jobstop => "JOBSTOP",
            Symbol::Taskarm => "TASKARM",
            Symbol::Taskagn => "TASKAGN",
            Symbol::Taskdsrm => "TASKDSRM",
            Symbol::Tasknext => "TASKNEXT",
            Symbol::Tasknxt => "TASKNXT",
            Symbol::Endofjob => "ENDOFJOB",
            Symbol::Pinjkey => "PINJKEY",
            Symbol::Pinshow => "PINSHOW",
            Symbol::Pinnoshw => "PINNOSHW",
            Symbol::Pinsetd => "PINSETD",
            Symbol::Pinseto => "PINSETO",
            Symbol::Pinblank => "PINBLANK",
            Symbol::Pinkeyed => "PINKEYED",
            Symbol::Pinstd => "PINSTD",
            Symbol::Opererr => "OPERERR",
            Symbol::Pinflash => "PINFLASH",
            Symbol::Pindisp => "PINDISP",
            Symbol::Pinansr => "PINANSR",
            Symbol::Pinarg => "PINARG",
            Symbol::Pinval => "PINVAL",
            Symbol::Taskover => "TASKOVER",
            Symbol::Taskend => "TASKEND",
            Symbol::T5over => "T5OVER",
            Symbol::Poodoo => "POODOO",
            Symbol::Bailout => "BAILOUT",
            Symbol::Chkfail => "CHKFAIL",
            Symbol::Abtstage => "ABTSTAGE",
            Symbol::Abtgo => "ABTGO",
            Symbol::Selectp => "SELECTP",
            Symbol::Selectt => "SELECTT",
            Symbol::Testend => "TESTEND",
            Symbol::Intpret => "INTPRET",
            Symbol::Ovfind => "OVFIND",
            Symbol::Fbank => "FBANK",
            Symbol::Jsave => "JSAVE",
            Symbol::Saveb => "SAVEB",
            Symbol::Svredo => "SVREDO",
            Symbol::Ebank => "EBANK",
        }
    }

    #[must_use]
    pub fn from_name(name: &str) -> Option<Symbol> {
        Symbol::ALL.into_iter().find(|s| s.name() == name)
    }

    /// Whether `@asm` may name it. Not `FBANK`: the compiler places the code in banks, and makes
    /// each transfer between them far itself; a write to it from `@asm` would jump into another.
    /// Not `RESUMEGO`, which only an `exit`'s dispatch may end in. Not `INTPRET`, whose
    /// interpretive code `@asm` can't write, nor `VAGREE`, which only interpretive code reaches,
    /// nor `SPSIN` and `SPCOS`, which `sin` and `cos` call under the `INHINT` they need, nor the
    /// words of a task's end save, which the restart path reads.
    #[must_use]
    pub const fn in_asm(self) -> bool {
        !matches!(
            self,
            Symbol::Fbank
                | Symbol::Resumego
                | Symbol::Intpret
                | Symbol::Vagree
                | Symbol::Spsin
                | Symbol::Spcos
                | Symbol::Jsave
                | Symbol::Saveb
                | Symbol::Svredo
                | Symbol::Ebank
        )
    }

    #[must_use]
    pub const fn kind(self) -> SymbolKind {
        match self {
            Symbol::Assrtval
            | Symbol::Failreg
            | Symbol::Newjob
            | Symbol::Tasknxt
            | Symbol::Testend
            | Symbol::Ovfind
            | Symbol::Fbank
            | Symbol::Time2
            | Symbol::Cdux
            | Symbol::Cduy
            | Symbol::Cduz
            | Symbol::Pipax
            | Symbol::Pipay
            | Symbol::Pipaz
            | Symbol::Rodcount
            | Symbol::Thrust
            | Symbol::Lrstat
            | Symbol::Lrcount
            | Symbol::Lrsel
            | Symbol::Lrreq33
            | Symbol::Lr33
            | Symbol::Lrtime
            | Symbol::Lrcdux
            | Symbol::Lrcduy
            | Symbol::Lrcduz
            | Symbol::Cduxcmd
            | Symbol::Cduycmd
            | Symbol::Cduzcmd
            | Symbol::Pinarg
            | Symbol::Pinval
            | Symbol::Jsave
            | Symbol::Saveb
            | Symbol::Svredo
            | Symbol::Ebank => SymbolKind::Erasable,
            _ => SymbolKind::Code,
        }
    }

    /// Whether the compiled program defines it, rather than the runtime.
    #[must_use]
    pub const fn is_the_programs(self) -> bool {
        matches!(
            self,
            Symbol::Exit
                | Symbol::Assrtval
                | Symbol::Agree
                | Symbol::Vagree
                | Symbol::Spsin
                | Symbol::Spcos
                | Symbol::Limit
                | Symbol::Testend
        )
    }
}

impl fmt::Display for Symbol {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.name())
    }
}

pub const GOJAM: &str = Symbol::Gojam.name();
pub const EXIT: &str = Symbol::Exit.name();
pub const ENDOFJOB: &str = Symbol::Endofjob.name();
pub const ASSRTVAL: &str = Symbol::Assrtval.name();
pub const FAILREG: &str = Symbol::Failreg.name();

/// The program's unswitched erasable: from the runtime's `END-UE` up to E3 at 01400, whose first
/// word is the runtime's `LST1` (docs/runtime.md section 2). yaYUL doesn't stop a program running
/// past it: it warns, and puts every word past 01377 at 01377. The harness checks `END-UE` in the
/// assembled runtime is the start here.
pub const PROGRAM_ERASABLE: std::ops::Range<u16> = 0o272..0o1400;

/// The switched erasable banks a program's workspaces can go in (proposal memory, 4.6): each
/// bank, the yaYUL address of the first of its words the program has, and how many it has. That
/// is E3 after `LST1`, the runtime's one word there, E4 to E6 whole, and E7 below the downlist's
/// index and pinball's words at its top (runtime/erasable.agc). Code reaches a bank's words at
/// 01400 to 01777 with `EBANK` set to it; yaYUL numbers bank n's words from 0400 × n, and never
/// checks an instruction's operand against `EBANK`. The harness checks the runtime takes none of
/// these words.
pub const SWITCHED_ERASABLE: [(u8, u16, u32); 5] = [
    (3, 0o1401, 255),
    (4, 0o2000, 256),
    (5, 0o2400, 256),
    (6, 0o3000, 256),
    (7, 0o3400, 174),
];

/// The words of fixed bank `bank` yaYUL lets code use: 1024, less the word it writes after the
/// last one used, the bank's "bugger word" (a checksum); and in bank 37 one more, since a `CADR`
/// of 37,3777 would be −0.
#[must_use]
pub const fn bank_words(bank: u8) -> u32 {
    if bank == 0o37 { 1022 } else { 1023 }
}

/// The words of each of banks 00 to 04 the runtime takes, the interpreter's included, as yaYUL's
/// usage table counts them (not the bugger word after a bank's last): it fills each from the
/// bank's start. Every program test checks a compiled program's banks against the table, these
/// included.
pub const RUNTIME_FIXED: [u32; 5] = [1002, 949, 956, 894, 1021];

/// The runtime's banks that need the superbank bit, and the words of each it takes: pinball's
/// (runtime/pinball/pinball.agc), 40 and 41, and 42, the job-context code reached by `SUPCALL`
/// and `JOBPARK` (the dispatch, the landing radar's requests). They are in no program's banks.
pub const SUPER_FIXED: [(u8, u32); 3] = [(0o40, 1019), (0o41, 406), (0o42, 165)];

/// The words of fixed bank `bank` the runtime takes: [`RUNTIME_FIXED`] for 00 to 04,
/// [`SUPER_FIXED`] for its superbank banks.
#[must_use]
pub const fn runtime_words(bank: u8) -> u32 {
    if (bank as usize) < RUNTIME_FIXED.len() {
        return RUNTIME_FIXED[bank as usize];
    }
    let mut i = 0;
    while i < SUPER_FIXED.len() {
        if SUPER_FIXED[i].0 == bank {
            return SUPER_FIXED[i].1;
        }
        i += 1;
    }
    0
}

/// The banks a program's code goes in: 05 to 37, then what the runtime leaves of 04 and 01. Bank
/// 00 is the interpreter's, 02 and 03 (fixed-fixed) the runtime's, and 40 to 43 need the
/// superbank bit, which a transfer between banks (`DXCH FBANK`) doesn't set.
pub const PROGRAM_BANKS: [u8; 29] = [
    0o05, 0o06, 0o07, 0o10, 0o11, 0o12, 0o13, 0o14, 0o15, 0o16, 0o17, 0o20, 0o21, 0o22, 0o23, 0o24, 0o25, 0o26, 0o27, 0o30, 0o31,
    0o32, 0o33, 0o34, 0o35, 0o36, 0o37, 0o04, 0o01,
];

/// The words of `bank` a program can have: what the runtime leaves of it.
#[must_use]
pub const fn program_words(bank: u8) -> u32 {
    bank_words(bank) - runtime_words(bank)
}

/// `FAILREG`'s three words: the first code, the second, the most recent. yaAGC's debugger prints a
/// word by a label, not as `FAILREG +1`, so the program's template names the other two.
pub const FAILREG_WORDS: [&str; 3] = [FAILREG, "FAILREG1", "FAILREG2"];

/// `TESTEND`'s two words, which say how a test program ended (see [`TestEnd`]), each by a label
/// for the debugger as `FAILREG`'s are.
pub const TEST_END_WORDS: [&str; 2] = [Symbol::Testend.name(), "TESTFAIL"];

/// How a program ended through one of the test states: `goto $tests::pass` or
/// `goto $tests::fail(code: n)`. Each writes its two words, [`TestEnd::words`], in `TESTEND` and
/// `TESTFAIL`, and ends the program as `done` does. A program that ends any other way leaves
/// both +0.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum TestEnd {
    Pass,
    /// `code` is from 1 to [`TestEnd::MAX_CODE`], so that the test says which `fail` it took.
    Fail {
        code: u16,
    },
}

impl TestEnd {
    /// The largest code a `fail` can give: a positive single word.
    pub const MAX_CODE: u16 = 0o37777;
    const PASS: u16 = 1;
    const FAIL: u16 = 2;

    /// What `TESTEND` and `TESTFAIL` hold after it.
    #[must_use]
    pub const fn words(self) -> [u16; 2] {
        match self {
            TestEnd::Pass => [Self::PASS, 0],
            TestEnd::Fail { code } => [Self::FAIL, code],
        }
    }

    /// How a program ended, from `TESTEND` and `TESTFAIL`: `None` if neither test state wrote
    /// them, and an error if they hold anything a test state doesn't write.
    pub fn from_words(words: [u16; 2]) -> Result<Option<Self>, String> {
        match words {
            [0, 0] => Ok(None),
            [Self::PASS, 0] => Ok(Some(TestEnd::Pass)),
            [Self::FAIL, code @ 1..=Self::MAX_CODE] => Ok(Some(TestEnd::Fail { code })),
            [end, code] => Err(format!("TESTEND holds {end:05o} {code:05o}, which no test state writes")),
        }
    }
}

impl fmt::Display for TestEnd {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            TestEnd::Pass => f.write_str("$tests::pass"),
            TestEnd::Fail { code } => write!(f, "$tests::fail(code: {code})"),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn names_round_trip() {
        for s in Symbol::ALL {
            assert_eq!(Symbol::from_name(s.name()), Some(s));
        }
        assert_eq!(Symbol::from_name("NOPE"), None);
    }

    #[test]
    fn test_ends_round_trip() {
        for end in [
            TestEnd::Pass,
            TestEnd::Fail { code: 1 },
            TestEnd::Fail { code: TestEnd::MAX_CODE },
        ] {
            assert_eq!(TestEnd::from_words(end.words()), Ok(Some(end)));
        }
        assert_eq!(TestEnd::from_words([0, 0]), Ok(None));
        assert!(TestEnd::from_words([2, 0]).is_err());
        assert!(TestEnd::from_words([1, 5]).is_err());
    }
}

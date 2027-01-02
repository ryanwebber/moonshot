//! The runtime's costs: every cost runtime/interface.moon declares, measured on yaAGC. The program
//! that measures them is the compiler's own template (`compiler::emit::TEMPLATE`) with the job
//! words, tables and code a compiled program would have, at several sizes, so a cost that grows
//! with the jobs, tasks or timers is measured at each.

use std::{collections::BTreeMap, fmt::Write, sync::OnceLock};

use agc::runtime::Symbol;
use compiler::analysis::wcet::{SELSTEP_SCAN, SELSTEP_WORD, STEPS};
use compiler::interface::{Behaviour, Cost, Mct, Quantity, Rupt, interface};
use harness::{Observation, Oracle, Script, Toolchain, WorkDir, YaAgc, oracle::Hit};

const SKIP_AGC_ENV: &str = "MOONSHOT_SKIP_AGC";

/// The jobs and tasks of one measuring program, and whether MAIN interprets. Every job's wake
/// entry and every task's entry can be on the timer list, so the timers are their sum.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct Size {
    jobs: usize,
    tasks: usize,
    interpreting: bool,
}

impl Size {
    fn timers(self) -> usize {
        self.jobs + self.tasks
    }
}

/// Jobs and tasks vary apart, so a cost's terms in each can be told apart; at least 2 jobs, so a
/// start has a row to start. Each size twice: with MAIN in basic code, and with MAIN interpreting.
const SIZES: [Size; 8] = {
    const fn size(jobs: usize, tasks: usize, interpreting: bool) -> Size {
        Size {
            jobs,
            tasks,
            interpreting,
        }
    }
    [
        size(2, 1, false),
        size(3, 5, false),
        size(4, 2, false),
        size(2, 4, false),
        size(2, 1, true),
        size(3, 5, true),
        size(4, 2, true),
        size(2, 4, true),
    ]
};

/// What a span measures.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Probe {
    /// A call, from the calling TC to the instruction after the calling sequence.
    Call(Symbol),
    /// A call that leaves the job, from the calling TC into the scheduler, `CHANJOB`'s `CHJREL`.
    Leave(Symbol),
    /// A transfer to an entry (`TCF RESUMEGO`, `TCF SWRETURN`), to the entry it reaches.
    Entry(Symbol),
    /// The scheduler, from its last arrival at `CHJREL` to the job's next instruction.
    Dispatch,
    /// Interpretive code with these ops (`lir::Interpretive`'s mnemonics), from the `TC INTPRET`
    /// to the instruction after its `EXIT`: an empty region's cost and each op's
    /// (`agc::interp::cost`).
    Region(&'static [&'static str]),
    /// `CHANJOB`'s walk of the rows a select left pending (`SELSTEP`), less the steps: its scan to a
    /// row's `SELDO`, its way round from a step back to `CHJREL`, and the scan that finds none. Not
    /// an interface cost: the WCET analysis's own figures (wcet.rs `SELSTEP_SCAN`, `SELSTEP_WORD`).
    Scan,
    /// An interrupt's whole run, from the instruction it comes in after to that instruction's
    /// next, less the instruction's own cycles: spun for (`Gen::spin`). T3RUPT's with nothing due;
    /// T4RUPT's is each 120 ms run, the one with pinball's tick (`PINT4`). A T4RUPT spin measures
    /// each of its runs as the kind it is (`Span::spun`).
    Rupt(Rupt),
    /// A 20 ms T4RUPT run that turns the relays off after a send (`QUIKOFF`): its `pass`.
    T4Pass,
    /// Any other 20 ms T4RUPT run, which looks for a display word to send (`DSPOUTSB`), or finds
    /// none and goes back to 120 ms (`NODSPY`): its `send`.
    T4Send,
    /// T5RUPT's run with the T5 task's row, armed or not, less the task's own `TCF T5OVER`: in the
    /// interpreting sizes' programs, which have one (`T5ROW`); the others' T5RUPT has none.
    T5Task,
    /// The same run with the row's step left pending by a select (`STCATCH`): its `task` and its
    /// `step`.
    T5Step,
    /// What one entry due adds to a T3RUPT run: from `T3NEXT` to the next `T3NEXT`, less a task's
    /// own code (its second part).
    Due(Due),
    /// The scheduler finding no job ready: from its last arrival at `CHANJOB` to `ADVAN`, the idle
    /// loop, past `DUMMYJOB`'s `RELINT`. Each round of `ADVAN` is a shorter stretch.
    Idle,
}

/// An entry due at a T3RUPT: a job's wake, an entry disarmed on the list, or a task.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Due {
    Wake,
    Disarmed,
    Task,
}

/// A timer entry: a job's wake entry, in its slot, or a task's entry.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Entry {
    Wake(usize),
    Task(usize),
}

impl Entry {
    fn address(self) -> String {
        match self {
            Entry::Wake(row) => format!("SLOT{row:04} +2"),
            Entry::Task(row) => format!("TSK{row:04}"),
        }
    }

    /// The armed word the runtime writes: a job's row, or minus a task's.
    fn armed(self) -> i32 {
        match self {
            Entry::Wake(row) => row as i32,
            Entry::Task(row) => -(row as i32),
        }
    }
}

/// A double-length time or value: its upper and lower words.
type Dp = (i32, i32);

/// One span to measure: from the first arrival at `from` (after the first arrival at `after`, when
/// there is one) to the first arrival at `to` after it, split at the first arrival at each of
/// `parts` in turn.
#[derive(Debug, Clone)]
struct Span {
    probe: Probe,
    variant: &'static str,
    after: Option<String>,
    from: String,
    to: String,
    parts: &'static [&'static str],
    /// A spin: `from` is a loop of the same cycles each time round, `to` the loop's end, and one
    /// interrupt comes in while it runs. What's measured is the round it came in less the least.
    spin: bool,
}

/// What one span measured: each part's MCTs, which add up to the span's.
#[derive(Debug, Clone)]
struct Measured {
    probe: Probe,
    variant: &'static str,
    parts: Vec<u64>,
}

impl Measured {
    fn total(&self) -> u64 {
        self.parts.iter().sum()
    }
}

/// The MCTs from one arrival to a later one, less the timers' increments between.
fn code_cycles(from: &Hit, to: &Hit) -> u64 {
    (to.cycle - from.cycle) - (to.timers - from.timers)
}

impl Span {
    fn measure(&self, hits: &[Hit]) -> Option<Vec<Measured>> {
        let find = |label: &str, after: usize| hits[after..].iter().position(|hit| hit.label == label).map(|i| i + after);
        let start = match &self.after {
            Some(after) => find(after, 0)? + 1,
            None => 0,
        };
        let mut from = find(&self.from, start)?;
        let to = find(&self.to, from + 1)?;
        if self.spin {
            return Some(self.spun(&hits[from..=to]));
        }
        if matches!(self.probe, Probe::Dispatch | Probe::Idle) {
            from = (from..to).rev().find(|&i| hits[i].label == "CHJREL")?;
        }
        assert!(
            !hits[from..to].iter().any(|hit| hit.label == "NOQRSM"),
            "{:?} {:?}: an interrupt came in, so its cycles would be counted: quiet() before it",
            self.probe,
            self.variant
        );
        let mut bounds = vec![from];
        for part in self.parts {
            let at = find(part, bounds.last().unwrap() + 1).filter(|&at| at < to)?;
            bounds.push(at);
        }
        bounds.push(to);
        let mut parts: Vec<u64> = bounds.windows(2).map(|w| code_cycles(&hits[w[0]], &hits[w[1]])).collect();
        if self.probe == Probe::Due(Due::Task) {
            parts.remove(1); // The task's own code, its run's cost.
        }
        Some(vec![Measured {
            probe: self.probe,
            variant: self.variant,
            parts,
        }])
    }

    /// A spin's hits, from the loop's first round to its end: each round with an interrupt in it
    /// less the least round, the worst of them. A T4RUPT spin has several runs, each measured as
    /// the kind it is, by the labels it hits: the 120 ms run, with pinball's tick (`PINT4`), as
    /// T4RUPT's `cost`; a 20 ms run that turns the relays off (`QUIKOFF`) as its `pass`; any other
    /// 20 ms run, which looks for a word to send, as its `send`. Each kind the spin ran is one [`Measured`], its worst run.
    fn spun(&self, hits: &[Hit]) -> Vec<Measured> {
        let what = format!("{:?} {:?}", self.probe, self.variant);
        let rupts: Vec<usize> = (0..hits.len()).filter(|&i| hits[i].label == "NOQRSM").collect();
        let t4 = self.probe == Probe::Rupt(Rupt::T4);
        assert!(
            rupts.len() == 1 || t4,
            "{what}: {} interrupts in the spin, not 1",
            rupts.len()
        );
        let rounds: Vec<usize> = (0..hits.len()).filter(|&i| hits[i].label == self.from).collect();
        let least = rounds
            .windows(2)
            .map(|w| code_cycles(&hits[w[0]], &hits[w[1]]))
            .min()
            .unwrap_or_else(|| panic!("{what}: no round"));
        let mut worst: BTreeMap<&str, (Probe, u64)> = BTreeMap::new();
        for w in rounds.windows(2).filter(|w| rupts.iter().any(|&r| w[0] < r && r < w[1])) {
            let run = &hits[w[0]..w[1]];
            let hit = |label: &str| run.iter().any(|hit| hit.label == label);
            let probe = match self.probe {
                Probe::Rupt(Rupt::T4) if !hit("T4RUPT") => continue,
                Probe::Rupt(Rupt::T4) if hit("PINT4") => Probe::Rupt(Rupt::T4),
                Probe::Rupt(Rupt::T4) if hit("QUIKOFF") => Probe::T4Pass,
                Probe::Rupt(Rupt::T4) => Probe::T4Send,
                probe => probe,
            };
            let cycles = code_cycles(&hits[w[0]], &hits[w[1]]) - least;
            let entry = worst.entry(probe_name(probe)).or_insert((probe, 0));
            entry.1 = entry.1.max(cycles);
        }
        assert!(!worst.is_empty(), "{what}: the interrupt came outside the loop's rounds");
        worst
            .into_values()
            .map(|(probe, cycles)| Measured {
                probe,
                variant: self.variant,
                parts: vec![cycles],
            })
            .collect()
    }
}

/// A probe's name, to key a spin's kinds of run by.
fn probe_name(probe: Probe) -> &'static str {
    match probe {
        Probe::Rupt(rupt) => rupt.name(),
        Probe::T4Pass => "T4RUPT pass",
        Probe::T4Send => "T4RUPT send",
        _ => "other",
    }
}

/// The code of one measuring program, in switched banks from 05, each with its own helpers and
/// constants.
struct Gen {
    size: Size,
    code: String,
    bank: u16,
    /// The words of code in the bank so far.
    words: usize,
    /// The bank's constants: their text and labels.
    pool: Vec<(String, String)>,
    labels: usize,
    spans: Vec<Span>,
}

/// Where a bank's code stops and the next bank begins, to leave room for the constants.
const BANK_CODE: usize = 760;

impl Gen {
    fn new(size: Size) -> Self {
        let mut g = Gen {
            size,
            code: String::new(),
            bank: 0o5,
            words: 0,
            pool: Vec::new(),
            labels: 0,
            spans: Vec::new(),
        };
        g.begin_bank();
        g
    }

    fn line(&mut self, label: &str, op: &str, operand: &str) {
        writeln!(self.code, "{label}\t\t{op}\t{operand}").unwrap();
        self.words += if op == "2CADR" { 2 } else { 1 };
    }

    fn op(&mut self, op: &str, operand: &str) {
        self.line("", op, operand);
    }

    /// Interrupts on again between scenarios, and an instruction for a pending T4RUPT to come in
    /// before the next INHINT: the scenarios run inhibited, and with no interrupt for 140 ms the
    /// rupt lock restarts the AGC.
    fn relint(&mut self) {
        self.op("RELINT", "");
        self.op("NOOP", "");
    }

    /// With interrupts on, brings T4RUPT and T5RUPT in now and waits for them, so the next are
    /// 100 ms or more away: the spans after this one let interrupts in (ALARM's RELINT, a
    /// dispatch), and one in a span would be counted as its cost.
    fn quiet(&mut self) {
        // TIME3 at 0 first, its overflow 16384 cs away: one an earlier scenario left due would
        // come in at the scheduler's RELINT, inside a leave's span.
        self.room(24);
        self.op("INHINT", "");
        self.op("CAF", "ZERO");
        self.op("TS", "TIME3");
        self.op("RELINT", "");
        let early = self.dec(16383);
        for (counter, reset) in [("TIME4", 16372), ("TIME5", 16374)] {
            let wait = self.label();
            let reset = self.dec(-reset);
            self.op("CAF", &early);
            self.op("TS", counter);
            // NEWJOB read each round, for the Night Watchman: after a display, T4RUPT runs every
            // 20 ms until the relays are written, which can take longer than its 0.64 s.
            self.line(&wait, "CA", "NEWJOB");
            self.op("CA", counter);
            self.op("AD", &reset);
            self.op("EXTEND", "");
            self.op("BZF", "+2");
            self.op("TCF", &wait);
        }
    }

    /// Waits, under INHINT, for TIME3's next count: the code after it has most of a cs before
    /// the one after. TIME3 is well short of its overflow (quiet() zeroes it).
    fn tick(&mut self) {
        let wait = self.label();
        self.op("CA", "TIME3");
        self.op("TS", "WCNT");
        self.line(&wait, "CS", "TIME3");
        self.op("AD", "WCNT");
        self.op("EXTEND", "");
        self.op("BZF", &wait);
    }

    fn label(&mut self) -> String {
        self.labels += 1;
        format!("V{:04}", self.labels)
    }

    /// A label for a constant word in this bank's pool.
    fn constant(&mut self, text: String) -> String {
        if let Some((_, label)) = self.pool.iter().find(|(t, _)| *t == text) {
            return label.clone();
        }
        let label = format!("K{:02o}{:03}", self.bank, self.pool.len());
        self.pool.push((text, label.clone()));
        label
    }

    fn dec(&mut self, value: i32) -> String {
        self.constant(format!("DEC\t{value}"))
    }

    fn dp(&mut self, (upper, lower): Dp) -> String {
        self.constant(format!("DEC\t{upper}\n\t\tDEC\t{lower}"))
    }

    fn adres(&mut self, address: &str) -> String {
        self.constant(format!("ADRES\t{address}"))
    }

    fn helper(&self, name: &str) -> String {
        format!("{name}{:02o}", self.bank)
    }

    /// The bank's helpers: MKENT links the entry in A with the due time in WDUE and the armed word
    /// in WARM; CLEAN takes everything off the timer list, puts the clock at (1, 100), selects
    /// P01 and sets T3 by the empty list.
    fn begin_bank(&mut self) {
        writeln!(self.code, "\n\t\tBANK\t{:02o}\n\t\tCOUNT*\t$$/PROG", self.bank).unwrap();
        self.words = 0;
        let mkent = self.helper("MKENT");
        self.line(&mkent, "TS", "WENT");
        self.op("CA", "Q");
        self.op("TS", "WQ");
        self.op("EXTEND", "");
        self.op("DCA", "WDUE");
        self.op("INDEX", "WENT");
        self.op("DXCH", "0");
        self.op("CA", "WARM");
        self.op("INDEX", "WENT");
        self.op("TS", "2");
        self.op("CA", "WENT");
        self.op("TC", "BANKCALL"); // TMRLINK and SETT3 are in bank 04.
        self.op("CADR", "TMRLINK");
        let ready = self.helper("READY");
        self.op("TC", &ready);
        self.op("TC", "WQ");
        let clean = self.helper("CLEAN");
        self.line(&clean, "CA", "Q");
        self.op("TS", "CLNQ");
        self.op("CAF", "ZERO");
        for row in 1..=self.size.jobs {
            self.op("TS", &format!("SLOT{row:04} +4"));
            self.op("TS", &format!("SLOT{row:04} +5"));
        }
        for row in 1..=self.size.tasks {
            self.op("TS", &format!("TSK{row:04} +2"));
            self.op("TS", &format!("TSK{row:04} +3"));
        }
        let nselw = (self.size.jobs + self.size.tasks).div_ceil(14).max(1);
        for word in 0..nselw {
            self.op("TS", &format!("SELTODO +{word}"));
            self.op("TS", &format!("SELSTOP +{word}"));
        }
        self.op("CS", "ONE");
        self.op("TS", "TMRHEAD");
        self.op("CAF", "ONE");
        self.op("TS", "SELPROG");
        self.op("TS", "SELPEND"); // A row may be pending: each catch-up tests its bit.
        self.clock((1, 100));
        self.op("TC", "BANKCALL");
        self.op("CADR", "SETT3");
        self.op("TC", &ready);
        self.op("TC", "CLNQ");
        // READY sets the ready word from the job words and armed words, as RDYALL does: the
        // scenarios set those words directly.
        self.line(&ready, "CA", "Q");
        self.op("TS", "RDQ");
        self.op("CAF", "ZERO");
        self.op("TS", "RDYW");
        for row in 1..=self.size.jobs {
            let next = format!("RD{:02o}{row:03}", self.bank);
            let bit = self.dec(1 << (row - 1));
            let word = "RDYW";
            self.op("CA", &format!("J{row:04}"));
            self.op("EXTEND", "");
            self.op("BZF", &next);
            self.op("CA", &format!("SLOT{row:04} +4"));
            self.op("EXTEND", "");
            self.op("BZF", "+2");
            self.op("TCF", &next);
            self.op("CA", word);
            self.op("AD", &bit);
            self.op("TS", word);
            self.line(&next, "NOOP", "");
        }
        self.op("TC", "RDQ");
    }

    /// Ends the bank with its constants if `words` more wouldn't fit, and goes on in the next.
    fn room(&mut self, words: usize) {
        if self.words + words <= BANK_CODE {
            return;
        }
        let next = format!("NEXT{:02o}", self.bank + 1);
        self.op("TC", "POSTJUMP");
        self.op("CADR", &next);
        self.end_bank();
        self.bank += 1;
        self.begin_bank();
        self.line(&next, "NOOP", "");
    }

    fn end_bank(&mut self) {
        for (text, label) in std::mem::take(&mut self.pool) {
            writeln!(self.code, "{label}\t\t{text}").unwrap();
        }
    }

    fn clean(&mut self) {
        let clean = self.helper("CLEAN");
        self.op("TC", &clean);
    }

    fn clock(&mut self, now: Dp) {
        let k = self.dp(now);
        self.op("EXTEND", "");
        self.op("DCA", &k);
        self.op("DXCH", "TIME2");
    }

    fn al(&mut self, value: Dp) {
        let k = self.dp(value);
        self.op("EXTEND", "");
        self.op("DCA", &k);
    }

    fn set(&mut self, word: &str, value: i32) {
        match value {
            0 => self.op("CAF", "ZERO"),
            1 => self.op("CAF", "ONE"),
            _ => {
                let k = self.dec(value);
                self.op("CAF", &k);
            }
        }
        self.op("TS", word);
        if word.starts_with("J0") || word.starts_with("SLOT") {
            self.ready();
        }
    }

    /// The ready word again, after a job word or armed word set directly.
    fn ready(&mut self) {
        let ready = self.helper("READY");
        self.op("TC", &ready);
    }

    /// Puts `entry` on the timer list, due at `due`.
    fn link(&mut self, entry: Entry, due: Dp) {
        let k = self.dp(due);
        self.op("EXTEND", "");
        self.op("DCA", &k);
        self.op("DXCH", "WDUE");
        let armed = entry.armed();
        self.set("WARM", armed);
        let address = self.adres(&entry.address());
        self.op("CAF", &address);
        let mkent = self.helper("MKENT");
        self.op("TC", &mkent);
    }

    /// Every entry but `but`, the job wakes before the tasks.
    fn others(&self, but: &[Entry]) -> Vec<Entry> {
        (1..=self.size.jobs)
            .map(Entry::Wake)
            .chain((1..=self.size.tasks).map(Entry::Task))
            .filter(|e| !but.contains(e))
            .collect()
    }

    /// A span from a fresh label `from` at the next instruction, to a label the caller places.
    fn span(&mut self, probe: Probe, variant: &'static str, to: &str, parts: &'static [&'static str]) -> String {
        let from = self.label();
        self.spans.push(Span {
            probe,
            variant,
            after: None,
            from: from.clone(),
            to: to.to_owned(),
            parts,
            spin: false,
        });
        from
    }

    /// The dispatch after the call at `from`: from the last arrival at `CHJREL` before `to`.
    fn dispatch(&mut self, from: &str, variant: &'static str, to: &str) {
        self.spans.push(Span {
            probe: Probe::Dispatch,
            variant,
            after: None,
            from: from.to_owned(),
            to: to.to_owned(),
            parts: &[],
            spin: false,
        });
    }

    /// A call measured from its TC to the instruction after `data`, its inline words.
    fn call(&mut self, symbol: Symbol, variant: &'static str, data: &[String], parts: &'static [&'static str]) {
        let back = self.label();
        let from = self.span(Probe::Call(symbol), variant, &back, parts);
        self.line(&from, "TC", symbol.name());
        for word in data {
            self.op("", word);
        }
        self.line(&back, "NOOP", "");
    }

    /// Interpretive code, `lines` up to its `EXIT`, measured as a region of `ops`.
    fn region(&mut self, ops: &'static [&'static str], variant: &'static str, lines: &[String]) {
        let back = self.label();
        let from = self.span(Probe::Region(ops), variant, &back, &[]);
        self.line(&from, "TC", Symbol::Intpret.name());
        for line in lines {
            self.op("", line);
        }
        self.line(&back, "NOOP", "");
    }

    fn jobs_ready(&mut self, word: &str) {
        for row in 2..=self.size.jobs {
            self.op("CAF", word);
            self.op("TS", &format!("J{row:04}"));
        }
        self.ready();
    }

    /// With interrupts on, `trigger` (at most `words` long) and then a loop of 5 mct a round for 600 rounds, 35 ms, which
    /// the interrupt it brings in comes in: measured as `probe` when there is one. Returns the
    /// loop's label, for a span inside the interrupt to come after.
    fn spin(&mut self, probe: Option<(Probe, &'static str)>, words: usize, trigger: impl FnOnce(&mut Gen)) -> String {
        // About 28 ms: past the interrupt, and short of a 20 ms T4RUPT after it.
        self.spin_for(400, probe, words, trigger)
    }

    /// A spin of `rounds` rounds of 6 mct.
    fn spin_for(
        &mut self,
        rounds: i32,
        probe: Option<(Probe, &'static str)>,
        words: usize,
        trigger: impl FnOnce(&mut Gen),
    ) -> String {
        self.quiet();
        self.room(20 + words);
        let rounds = self.dec(rounds);
        let (round, body, done) = (self.label(), self.label(), self.label());
        self.op("CAF", &rounds);
        self.op("TS", "WCNT");
        trigger(self);
        self.line(&round, "CCS", "WCNT");
        self.op("TCF", &body);
        self.op("TCF", &done);
        self.line(&body, "TS", "WCNT");
        self.op("TCF", &round);
        self.line(&done, "NOOP", "");
        if let Some((probe, variant)) = probe {
            self.spans.push(Span {
                probe,
                variant,
                after: None,
                from: round.clone(),
                to: done,
                parts: &[],
                spin: true,
            });
        }
        round
    }

    /// Brings in the interrupt that `counter` overflowing requests, two ticks on: 10 to 20 ms
    /// from here, inside a spin's rounds.
    fn overflow(&mut self, counter: &str) {
        self.set(counter, 16382);
    }
}

/// T5RUPT's runs with the T5 task's row: disarmed, armed (T5RUN's way in, T3TASK's and T5OVER's),
/// and armed with its row's step pending.
fn t5_task(g: &mut Gen) {
    g.spin(Some((Probe::T5Task, "disarmed")), 4, |g| g.overflow("TIME5"));
    let armed = -i32::try_from(g.size.tasks + 1).expect("rows fit");
    g.spin(Some((Probe::T5Task, "armed")), 6, |g| {
        g.set("TSKT5 +2", armed);
        g.overflow("TIME5");
    });
    g.set("TSKT5 +2", 0);
    // And with its row's step pending, a select's stop then start: TASKDSRA, then TASKNOW's arm.
    let row = g.size.jobs + g.size.tasks;
    let word = format!("+{}", row / 14);
    g.spin(Some((Probe::T5Step, "armed, its step pending")), 14, |g| {
        g.set("TSKT5 +2", armed);
        g.set("SELPEND", 1);
        let bit = g.dec(1 << (13 - row % 14));
        g.op("CAF", &bit);
        g.op("TS", &format!("SELTODO {word}"));
        g.op("TS", &format!("SELSTOP {word}"));
        g.overflow("TIME5");
    });
    g.set("TSKT5 +2", 0);
    g.set(&format!("SELTODO {word}"), 0);
    g.set(&format!("SELSTOP {word}"), 0);
}

/// The scenarios, in MAIN's code. Each timer scenario runs under INHINT from a clean list.
fn scenarios(g: &mut Gen) {
    let size = g.size;
    // An abort or a restart leaves MAIN at its start, and WRST says where it goes on (aborts).
    g.line("MAIN", "CCS", "WRST");
    g.op("TCF", "MAINRST");
    g.op("TCF", "MAINGO");
    g.line("MAINRST", "TC", "POSTJUMP");
    g.op("CADR", "PHASE3");
    g.line("MAINGO", "CA", "STEP");
    g.op("EXTEND", "");
    g.op("BZF", "+3");
    g.op("TC", "POSTJUMP");
    g.op("CADR", "PHASE2");
    g.clean();

    // Fixed costs.
    g.op("INHINT", "");
    g.call(Symbol::Clocknow, "", &[], &[]);
    g.call(Symbol::Engineon, "", &[], &[]);
    g.call(Symbol::Enginoff, "", &[], &[]);
    g.call(Symbol::Setthrst, "", &[], &[]);
    g.call(Symbol::Setjets, "", &[], &[]);
    g.call(Symbol::Settrim, "", &[], &[]);
    // SPSIN and SPCOS on each path: either side of every quarter turn, where DOUBLE and TS
    // overflow and ARG90 takes the limit, halfway between, and −0.
    let mut angles = vec![("-0".to_string(), "OCT\t77777".to_string())];
    for quarter in -2..=2 {
        for delta in [-1, 0, 1] {
            let angle: i32 = (quarter * 8192 + delta).clamp(-16383, 16383);
            angles.push((angle.to_string(), format!("DEC\t{angle}")));
        }
    }
    for angle in [-16382, -12288, -4096, 4096, 12288, 16382] {
        angles.push((angle.to_string(), format!("DEC\t{angle}")));
    }
    for (variant, word) in angles {
        let variant: &'static str = Box::leak(variant.into_boxed_str());
        g.room(8);
        for symbol in [Symbol::Spsin, Symbol::Spcos] {
            let word = g.constant(word.clone());
            g.op("CAF", &word);
            g.call(symbol, variant, &[], &[]);
        }
    }
    // The radar: a request asked, then one refused while it's in flight, then channel 13's bits
    // 1-4 cleared so that no RADARUPT comes. LRANT reads channel 33.
    g.op("CAF", "LOW4");
    g.call(Symbol::Lrreq, "asked", &[], &[]);
    g.op("CAF", "LOW4");
    g.call(Symbol::Lrreq, "refused", &[], &[]);
    g.op("CS", "LOW4");
    g.op("EXTEND", "");
    g.op("WAND", "CHAN13");
    g.call(Symbol::Lrant, "", &[], &[]);
    // The FDAI needles: bit 6 set (as SETTRIM), read, and driven.
    g.call(Symbol::Needset, "", &[], &[]);
    g.call(Symbol::Needbit, "", &[], &[]);
    g.call(Symbol::Needgo, "", &[], &[]);
    // The ATT HOLD discrete and the RHC, and the isolation valves.
    g.call(Symbol::Read31, "", &[], &[]);
    g.call(Symbol::Read32, "", &[], &[]);
    g.call(Symbol::Readscal, "", &[], &[]);
    g.op("CAF", "BIT13");
    g.call(Symbol::Lrmove, "", &[], &[]);
    for (variant, value) in [
        ("+ +", (5, 7)),
        ("+ -", (5, -7)),
        ("- +", (-5, 7)),
        ("- -", (-5, -7)),
        ("0 +", (0, 7)),
        ("max -", (16383, -16383)),
        ("min +", (-16383, 16383)),
    ] {
        g.al(value);
        g.call(Symbol::Agree, variant, &[], &[]);
    }
    for (variant, value) in [
        ("+", (5, 0)),
        ("-", (-5, 0)),
        ("0 +", (0, 5)),
        ("0 -", (0, -5)),
        ("0 0", (0, 0)),
    ] {
        g.al(value);
        g.call(Symbol::Limit, variant, &[], &[]);
    }
    g.relint();

    // The alarm, with 0 to 3 of FAILREG's words full.
    g.quiet();
    for (full, variant) in ["0 full", "1 full", "2 full", "3 full"].into_iter().enumerate() {
        let fill = |g: &mut Gen| {
            for word in 0..3 {
                g.set(&format!("FAILREG +{word}"), i32::from(word < full));
            }
        };
        fill(g);
        g.call(Symbol::Alarm, variant, &["OCT\t1234".into()], &[]);
        fill(g);
        g.call(Symbol::Chkfail, variant, &["OCT\t1234".into()], &[]);
        fill(g);
        g.op("INHINT", "");
        g.call(Symbol::Abtstage, variant, &["OCT\t1234".into()], &[]);
        g.relint();
    }
    for word in 0..3 {
        g.set(&format!("FAILREG +{word}"), 0);
    }

    // A save: SAVE to the routine, SWRETURN from its end back past the calling sequence.
    let routine = g.constant("CADR\tSAVRTN".into());
    for (variant, row) in [("job", "DEC\t1"), ("interrupt", "DEC\t0")] {
        g.op("INHINT", "");
        g.op("CAF", &routine);
        let back = g.label();
        let from = g.span(Probe::Call(Symbol::Save), variant, "SAVRTN", &[]);
        g.spans.push(Span {
            probe: Probe::Entry(Symbol::Swreturn),
            variant,
            after: Some(from.clone()),
            from: "SAVRTN".into(),
            to: back.clone(),
            parts: &[],
            spin: false,
        });
        g.line(&from, "TC", "SAVE");
        g.op("", row);
        g.line(&back, "RELINT", "");
        g.op("NOOP", "");
    }
    g.op("INHINT", "");
    g.call(Symbol::Ownword, "returns", &["DEC\t1".into()], &[]);
    g.relint();

    // A start of row 2, which P02 lists.
    g.op("INHINT", "");
    g.set("SELPROG", 2);
    g.set("J0002", 0);
    g.call(Symbol::Jobstart, "", &["DEC\t2".into()], &[]);
    g.set("J0002", 0);
    g.set("NEWJOB", 0);
    g.clean();
    g.relint();

    // Arming the last task, with the others before it on the list: due earlier (N), earlier
    // across the clock's wrap (F), or due at the same time with an armed word at least its (E).
    let target = Entry::Task(size.tasks);
    let row = format!("DEC\t{}", size.tasks);
    let others = g.others(&[target]);
    type Arm = (&'static str, Dp, Dp, Option<Dp>);
    let arms: [Arm; 11] = [
        ("E list", (1, 100), (1, 1100), Some((1, 1100))),
        ("N list", (1, 100), (1, 1100), Some((1, 1000))),
        ("F list", (0, 50), (0, 1000), Some((16383, 16000))),
        ("later node", (1, 100), (1, 1100), None),
        ("clamp", (1, 100), (1, 90), None),
        ("clamp, folded", (0, 50), (16383, 16000), None),
        ("T3 in 2^14 - 600, folded", (16383, 1000), (0, 400), None),
        ("T3 in 2^14 - 600", (5, 1000), (6, 400), None),
        ("T3 far", (1, 100), (3, 100), None),
        ("T3 soon", (1, 100), (1, 200), None),
        ("T3 at 2^14 - 1", (1, 100), (2, 99), None),
    ];
    for (symbol, list, parts) in [(Symbol::Taskarm, &arms, &["TMRLINK", "SETT3"][..])] {
        for &(variant, now, due, before) in list {
            g.room(23 + 9 * others.len());
            g.op("INHINT", "");
            g.clean();
            g.clock(now);
            match (variant, before) {
                (_, Some(node)) => {
                    for &entry in &others {
                        g.link(entry, node);
                    }
                }
                ("later node", None) => {
                    let (last, rest) = others.split_last().unwrap();
                    for &entry in rest {
                        g.link(entry, (1, 1000));
                    }
                    g.link(*last, (1, 1200));
                }
                _ => {}
            }
            g.al(due);
            g.call(symbol, variant, std::slice::from_ref(&row), parts);
            g.clean();
            g.relint();
        }
    }

    // TASKARM's catch-up (STCATCH): the arm of a row a select left to step, stopped by a select
    // whose program didn't list it and listed by the one after. The step disarms it, walking the
    // whole list, then arms it at now (it's periodic, and P01 lists it) past every other entry,
    // overdue; the arm then leaves it armed. With the others due at now (an E list) it costs the
    // same. One case only: more and the largest size's program runs past the Night Watchman.
    let r = size.jobs + size.tasks - 1;
    let (word, bit) = (r / 14, 1 << (13 - r % 14));
    g.room(30 + 9 * (others.len() + 1));
    g.op("INHINT", "");
    g.clean();
    g.clock((1, 1100));
    for &entry in &others {
        g.link(entry, (1, 1000));
    }
    g.link(target, (1, 1300));
    g.set(&format!("SELTODO +{word}"), bit);
    g.set(&format!("SELSTOP +{word}"), bit);
    g.al((1, 1200));
    g.call(Symbol::Taskarm, "a pending step", std::slice::from_ref(&row), &[]);
    g.clean();
    g.relint();

    // Taking an entry off the list, at its end.
    for (symbol, target) in [(Symbol::Jobstop, Entry::Wake(2)), (Symbol::Taskdsrm, Entry::Task(size.tasks))] {
        let row = match target {
            Entry::Wake(row) | Entry::Task(row) => format!("DEC\t{row}"),
        };
        let others = g.others(&[target]);
        for (variant, n, on) in [("at the end", others.len(), true), ("alone", 0, true), ("off", 0, false)] {
            g.room(14 + 9 * n);
            g.op("INHINT", "");
            g.clean();
            for &entry in &others[..n] {
                g.link(entry, (1, 1000));
            }
            if on {
                g.link(target, (1, 1100));
            }
            g.call(symbol, variant, std::slice::from_ref(&row), &["TMRUNLK"]);
            g.clean();
            g.relint();
        }
    }

    // A periodic task's own end save, its entry off the list.
    g.room(12);
    let entry = g.adres("TSK0001");
    g.op("INHINT", "");
    g.clean();
    g.op("CAF", &entry);
    g.op("TS", "T3ENTRY");
    g.al((1, 100));
    g.call(Symbol::Taskagn, "", &[], &[]);
    g.clean();
    g.relint();

    // A periodic task's next due time: up to 4 periods on, then now. Each variant starts with its
    // steps, which `steps` reads.
    for (variant, now, due, period) in [
        ("1 step", (1, 100), (1, 50), (0, 100)),
        ("1 step, folded", (0, 50), (16383, 16350), (0, 100)),
        ("2 steps", (1, 150), (1, 0), (0, 100)),
        ("2 steps, folded", (0, 50), (16383, 16300), (0, 100)),
        ("3 steps", (1, 250), (1, 0), (0, 100)),
        ("4 steps", (1, 350), (1, 0), (0, 100)),
        ("4 steps, then now", (100, 50), (90, 0), (0, 1)),
        ("4 steps, folded, then now", (0, 50), (16383, 16000), (0, 1)),
    ] {
        g.room(20);
        // After the room: a constant is in its bank.
        let entry = g.adres("TSK0001");
        g.op("INHINT", "");
        g.clean();
        g.clock(now);
        g.op("CAF", &entry);
        g.op("TS", "T3ENTRY");
        g.al(due);
        g.op("DXCH", "TSK0001");
        g.al(period);
        g.call(Symbol::Tasknext, variant, &[], &[]);
        g.clean();
        g.relint();
    }

    // A select of P00, which lists nothing: each job stops and each task is disarmed. Of P01, which
    // lists every task and no job: each job stops and each task is armed. Of P02, which lists every
    // job and no task: each job starts and each task is disarmed. With the jobs' wakes or the
    // tasks' entries on the list, a stop or a disarm unlinks them.
    let wakes: Vec<Entry> = (1..=size.jobs).map(Entry::Wake).collect();
    let tasks: Vec<Entry> = (1..=size.tasks).map(Entry::Task).collect();
    for (variant, program, on) in [
        ("P00", 0, &[][..]),
        ("P00, wakes on", 0, &wakes[..]),
        ("P00, tasks on", 0, &tasks[..]),
        ("P01", 1, &[][..]),
        ("P01, wakes on", 1, &wakes[..]),
        ("P02", 2, &[][..]),
        ("P02, tasks on", 2, &tasks[..]),
    ] {
        g.room(20 + 9 * on.len() + 2 * size.jobs);
        g.op("INHINT", "");
        g.clean();
        for &entry in on {
            g.link(entry, (1, 1000));
        }
        g.set("A", program);
        g.call(Symbol::Selectp, variant, &[], &[]);
        g.set("J0001", 1);
        g.jobs_ready("ZERO");
        g.set("MODREG", 0);
        g.set("NEWJOB", 0);
        g.clean();
        g.relint();
    }

    // A task's select, SELECTT, the two steps it takes at their worst: P02 then, its walk pending, P01,
    // from task 1 with MAIN as CURJOB. P02 lists no task, so the merge sets task 1's stop: the step
    // of the root's row disarms it, then arms it at now, as P01 lists it and it's periodic. P01
    // lists no job, so CURJOB's step stops MAIN, unlinking its wake. Every entry is on the list,
    // task 1's last and MAIN's wake before it, so each unlink walks it all, and the rest overdue,
    // so the arm at now walks past them.
    let all: Vec<Entry> = wakes.iter().chain(&tasks).copied().collect();
    g.room(30 + 9 * all.len() + 2 * size.jobs);
    g.op("INHINT", "");
    g.clean();
    for &entry in &all {
        let due = match entry {
            Entry::Task(1) => (1, 2000),
            Entry::Wake(1) => (1, 1900),
            _ => (1, 50),
        };
        g.link(entry, due);
    }
    g.set("RUNROOT", 0);
    g.set("A", 2);
    g.op("TC", "SELECTP");
    g.set("RUNROOT", -1);
    g.set("A", 1);
    g.call(Symbol::Selectt, "P02 then P01, from a task", &[], &[]);
    g.set("RUNROOT", 1);
    g.set("J0001", 1);
    g.jobs_ready("ZERO");
    g.set("MODREG", 0);
    g.set("NEWJOB", 0);
    g.clean();
    g.relint();

    // The yield, with every row ready at the same priority: MAIN, the first row, wins.
    g.quiet();
    g.room(40);
    g.jobs_ready("BIT14");
    let back = g.label();
    let from = g.span(Probe::Leave(Symbol::Chang1), "all ready", "CHJREL", &[]);
    g.dispatch(&from, "resumed, all ready", &back);
    g.line(&from, "TC", "CHANG1");
    g.line(&back, "NOOP", "");
    g.jobs_ready("ZERO");

    // The yield again with the last row pending, its step a disarm, as P00 lists no task: from the
    // leave's arrival at CHJREL, CHANJOB's scan to its SELDO; from the step's return (CHJSTEPD), the
    // way round to CHJREL and the scan that finds no row left, to JOBPARK0.
    let r = size.jobs + size.tasks - 1;
    let (word, bit) = (r / 14, 1 << (13 - r % 14));
    g.quiet();
    g.room(30);
    g.op("INHINT", "");
    g.clean();
    g.set(&format!("SELTODO +{word}"), bit);
    g.set("SELPROG", 0);
    let (from, back) = (g.label(), g.label());
    for (variant, start, to, parts) in [
        ("to the last row", "CHJREL", "SELDO", &[][..]),
        ("round a step, then none left", "CHJSTEPD", "JOBPARK0", &["CHJREL"][..]),
    ] {
        g.spans.push(Span {
            probe: Probe::Scan,
            variant,
            after: Some(from.clone()),
            from: start.to_owned(),
            to: to.to_owned(),
            parts,
            spin: false,
        });
    }
    g.line(&from, "TC", "CHANG1");
    // The walk left no row pending, as the next dispatch's measure needs.
    g.line(&back, "CAF", "ONE");
    g.op("TS", "SELPROG");

    // An exit's dispatch to point 2.
    g.op("INHINT", "");
    g.set("J0001", 2);
    let from = g.span(Probe::Entry(Symbol::Resumego), "", "RGARM", &[]);
    g.line(&from, "TCF", "RESUMEGO");
    g.line("RGARM", "CAF", "ONE");
    g.op("TS", "J0001");

    // OWNWORD of a job a select sent to its start, with every row ready: it begins again at MAIN.
    g.jobs_ready("BIT14");
    g.set("STEP", 1);
    g.op("INHINT", "");
    g.op("CAF", "BIT14");
    g.op("TS", "J0001");
    let from = g.span(Probe::Leave(Symbol::Ownword), "to its start", "CHJREL", &[]);
    g.dispatch(&from, "started, all ready", "MAIN");
    g.line(&from, "TC", "OWNWORD");
    g.op("DEC", "1");
    g.op("TC", "POSTJUMP");
    g.op("CADR", "PHASE2");

    g.end_bank();
    g.bank += 1;
    g.begin_bank();
    g.line("PHASE2", "NOOP", "");
    g.jobs_ready("ZERO");

    // A sleep of MAIN, its wake entry after the others: due just before (N), across the clock's
    // wrap (F), or at the same time from a higher row (E: the other jobs'). E again with the wake
    // in the next upper word, the difference folded: SETT3's longest way, as TASKARM's
    // "T3 in 2^14 - 600, folded" takes it.
    let target = Entry::Wake(1);
    let others = g.others(&[target]);
    for (variant, now, due, before) in [
        ("E list, wrapped", (16383, 16380), (0, 2), (0, 2)),
        ("E list", (1, 100), (1, 104), (1, 104)),
        ("N list", (1, 100), (1, 104), (1, 103)),
        ("F list", (0, 50), (0, 54), (16383, 16000)),
    ] {
        // The other jobs asleep: woken before MAIN (N, F), each starts and ends at once (OTHER).
        g.jobs_ready("BIT14");
        g.quiet();
        g.room(26 + 9 * others.len());
        g.op("INHINT", "");
        g.clean();
        g.clock(now);
        for &entry in &others {
            let node = match (variant, entry) {
                ("E list", Entry::Task(_)) => (1, 103),
                ("E list, wrapped", Entry::Task(_)) => (0, 1),
                _ => before,
            };
            g.link(entry, node);
        }
        // The links take a few cs at the larger sizes: now again, so the wake is still ahead. F's
        // others are due: SETT3 brings T3RUPT in at the next tick, so the span starts at one.
        if variant == "F list" {
            g.tick();
        }
        g.clock(now);
        g.al(due);
        let back = g.label();
        let from = g.span(Probe::Leave(Symbol::Sleepjob), variant, "CHJREL", &["TMRLINK", "SETT3"]);
        g.dispatch(&from, "woken", &back);
        g.line(&from, "TC", "SLEEPJOB");
        g.line(&back, "INHINT", "");
        g.clean();
        g.jobs_ready("ZERO");
        g.relint();
    }

    // JOBSLEEP, a flash's sleep: its own path doesn't touch the list. Here MAIN's wake entry is
    // already linked, so the clock wakes it as a JOBWAKE would.
    g.quiet();
    g.room(30);
    g.op("INHINT", "");
    g.clean();
    g.link(Entry::Wake(1), (1, 104));
    g.op("TC", "BANKCALL");
    g.op("CADR", "SETT3");
    g.relint();
    let back = g.label();
    let from = g.span(Probe::Leave(Symbol::Jobsleep), "", "CHJREL", &[]);
    g.line(&from, "TC", "JOBSLEEP");
    g.line(&back, "INHINT", "");
    g.clean();
    g.relint();

    // The idle path: MAIN sleeps with every other job asleep, so the dispatch scans each row and
    // finds none ready.
    let others: Vec<Entry> = (2..=size.jobs).map(Entry::Wake).collect();
    g.quiet();
    g.room(30 + 11 * others.len());
    g.op("INHINT", "");
    g.clean();
    g.jobs_ready("BIT14");
    for &entry in &others {
        g.link(entry, (1, 5000));
    }
    g.al((1, 103));
    let back = g.label();
    let from = g.label();
    g.spans.push(Span {
        probe: Probe::Idle,
        variant: "all asleep",
        after: None,
        from: from.clone(),
        to: "ADVAN".into(),
        parts: &[],
        spin: false,
    });
    g.line(&from, "TC", "SLEEPJOB");
    g.line(&back, "INHINT", "");
    g.clean();
    g.jobs_ready("ZERO");
    g.set("NEWJOB", 0);
    g.relint();

    // The interrupts, each run alone. The stub's is T6RUPT's, whose lead-in is the longest.
    g.spin(Some((Probe::Rupt(Rupt::T4), "")), 4, |g| g.overflow("TIME4"));
    if size.interpreting {
        t5_task(g);
    } else {
        g.spin(Some((Probe::Rupt(Rupt::T5), "")), 4, |g| g.overflow("TIME5"));
    }
    // T4RUPT's DSPOUT (T4RUPT_PROGRAM.agc), each run measured and classed by what it ran: a run
    // with pinball's tick (PINT4) is the 120 ms run, a 20 ms run that turns the relays off
    // (QUIKOFF) is a pass, any other is a send. The lamps and two DSPTAB words to send: the 120 ms run that sends the
    // lamps, then the 20 ms passes, each word's send, the relays off after it, and the pass that
    // finds nothing and goes back to 120 ms. Then one word the scan from DSPCNT 2 finds after its
    // most looks (2, 1, 0, 10, 9: DSPTAB +8), and one past them (DSPTAB +7, which the scan gives up
    // on and the next send finds), with the lamps and without, when the 120 ms run sends it.
    let display: [&[(&str, i32)]; 5] = [
        &[("DSPTAB +11D", -1), ("DSPTAB", -1), ("DSPTAB +10D", -1), ("NOUT", 2)],
        &[("DSPTAB +11D", -1), ("DSPCNT", 2), ("DSPTAB +10D", -1), ("NOUT", 1)],
        &[("DSPCNT", 2), ("DSPTAB +10D", -1), ("NOUT", 1)],
        &[("DSPTAB +11D", -1), ("DSPCNT", 2), ("DSPTAB +9D", -1), ("NOUT", 1)],
        &[("DSPCNT", 2), ("DSPTAB +9D", -1), ("NOUT", 1)],
    ];
    for (variant, words) in [
        "two words",
        "one word",
        "120 ms send",
        "one word past the looks",
        "120 ms send past the looks",
    ]
    .into_iter()
    .zip(display)
    {
        g.spin_for(2000, Some((Probe::Rupt(Rupt::T4), variant)), 12, |g| {
            g.op("INHINT", "");
            for &(word, value) in words {
                g.set(word, value);
            }
            g.overflow("TIME4");
            g.relint();
        });
    }
    // The same two words with pinball's tick at its dearest, T4RUPT's dearest run: the lights
    // test's 5 s and the monitor's second both run out, and each starts the DSKY job (row 2, here
    // OTHER's), PRO up; or the lights test's start with the display slot busy, and the key bucket's
    // debt falling to 63 with a key waiting, the job's second start; or PRO goes down (channel 32
    // bit 14 clear, after PROSEEN saw it up), a tick that only queues it. Then passes: each count
    // counting, the display slot's, the key bucket's and V37's gap too, none run out; the slot free
    // with only a V37 answer waiting, in its gap (ENTDUE 4 X 128 + 64), or with nothing due; and the
    // monitor's second running out with the slot busy. None starts the job. The passes but one
    // are 120 ms sends: a 20 ms send's worst round can be a DSPOUT scan, not pinball's tick.
    // Each sets TSTCNT, MONCNT and HVYCNT (from `count`), then `pinball`'s words.
    const NONE: &[(&str, i32)] = &[];
    const KEYS: &[(&str, i32)] = &[("HVYCNT", 2), ("KEYDEBT", 64), ("KEYN", 1), ("SELCNT", 5)];
    const COUNTING: &[(&str, i32)] = &[("KEYDEBT", 5), ("SELCNT", 5)];
    const GATED: &[(&str, i32)] = &[("HVYCNT", 0), ("ENTDUE", 576), ("KEYDEBT", 5), ("SELCNT", 5)];
    const SECOND: &[(&str, i32)] = &[("MONCNT", 1), ("KEYDEBT", 5), ("SELCNT", 5)];
    const FREE: &[(&str, i32)] = &[("HVYCNT", 0), ("KEYDEBT", 5), ("SELCNT", 5)];
    for (probe, variant, words, chan32, count, pinball) in [
        (
            Probe::Rupt(Rupt::T4),
            "two words, lights test and monitor",
            display[0],
            0o77777,
            1,
            NONE,
        ),
        (Probe::Rupt(Rupt::T4), "two words, PRO pressed", display[0], 0o57777, 1, NONE),
        (
            Probe::Rupt(Rupt::T4),
            "120 ms send, lights test and monitor",
            display[2],
            0o77777,
            1,
            NONE,
        ),
        (
            Probe::Rupt(Rupt::T4),
            "120 ms send, PRO pressed",
            display[2],
            0o57777,
            1,
            NONE,
        ),
        (
            Probe::Rupt(Rupt::T4),
            "120 ms send, lights test and a key",
            display[2],
            0o77777,
            1,
            KEYS,
        ),
        (
            Probe::Rupt(Rupt::T4),
            "120 ms send past the looks, PRO pressed",
            display[4],
            0o57777,
            1,
            NONE,
        ),
        (
            Probe::Rupt(Rupt::T4),
            "two words, the counts counting",
            display[0],
            0o77777,
            3,
            COUNTING,
        ),
        (
            Probe::Rupt(Rupt::T4),
            "120 ms send, the counts counting",
            display[2],
            0o77777,
            3,
            COUNTING,
        ),
        (
            Probe::Rupt(Rupt::T4),
            "120 ms send, V37 in its gap",
            display[2],
            0o77777,
            3,
            GATED,
        ),
        (
            Probe::Rupt(Rupt::T4),
            "120 ms send, the slot free with nothing for it",
            display[2],
            0o77777,
            3,
            FREE,
        ),
        (
            Probe::Rupt(Rupt::T4),
            "120 ms send, the monitor's second with the slot busy",
            display[2],
            0o77777,
            3,
            SECOND,
        ),
        (
            Probe::Rupt(Rupt::T4),
            "two words, lights test and a key",
            display[0],
            0o77777,
            1,
            KEYS,
        ),
    ] {
        g.spin_for(2000, Some((probe, variant)), 50, |g| {
            g.op("INHINT", "");
            g.op("CA", "EBANK");
            g.op("TS", "PSAV");
            for &(word, value) in words {
                g.set(word, value);
            }
            g.op("CAF", "EBANK7");
            g.op("TS", "EBANK");
            g.code.push_str("\t\tEBANK=\tKEYQ\n");
            g.set("TSTCNT", count);
            g.set("MONSAVE", 1);
            g.set("MONCNT", count);
            g.set("HVYCNT", count - 1);
            g.set("PROSEEN", 0);
            g.set("KEYN", 0);
            for &(word, value) in pinball {
                g.set(word, value);
            }
            g.set("A", chan32);
            g.op("EXTEND", "");
            g.op("WRITE", "CHAN32");
            g.overflow("TIME4");
            g.relint();
        });
        g.op("INHINT", "");
        for word in [
            "TSTDUE", "MONDUE", "MONSAVE", "MONCNT", "KEYN", "MMDUE", "TSTCNT", "HVYCNT", "ENTDUE", "KEYDEBT", "SELCNT",
        ] {
            g.set(word, 0);
        }
    }
    g.set("A", 0o77777);
    g.op("EXTEND", "");
    g.op("WRITE", "CHAN32");
    g.code.push_str("\t\tEBANK=\tLST1\n");
    g.op("CA", "PSAV");
    g.op("TS", "EBANK");
    g.jobs_ready("ZERO");
    g.set("NEWJOB", 0);
    g.relint();
    g.spin(Some((Probe::Rupt(Rupt::Stub), "T6RUPT")), 8, |g| {
        g.set("TIME6", 1);
        g.op("CAF", "BIT15");
        g.op("EXTEND", "");
        g.op("WOR", "CHAN13");
    });
    // T3RUPT with nothing due: the list empty, its head due later, later in the next upper word (the
    // difference folded: SETT3's longest way), or far.
    for (variant, now, head) in [
        ("empty", (1, 110), None),
        ("not due", (1, 110), Some((1, 150))),
        ("not due, wrapped", (16383, 16380), Some((0, 20))),
        ("far", (1, 110), Some((3, 100))),
    ] {
        g.spin(Some((Probe::Rupt(Rupt::T3), variant)), 30, |g| {
            g.op("INHINT", "");
            g.clean();
            g.clock(now);
            if let Some(due) = head {
                g.link(Entry::Wake(2), due);
            }
            g.overflow("TIME3");
            g.relint();
        });
        g.op("INHINT", "");
        g.clean();
        g.relint();
    }
    // One entry due, with every other on the list after it: a wake, an entry disarmed, or a task
    // that stays armed and goes back on the list after every other entry.
    for (due, entry) in [
        (Due::Wake, Entry::Wake(2)),
        (Due::Disarmed, Entry::Wake(2)),
        (Due::Task, Entry::Task(1)),
    ] {
        let others = g.others(&[entry]);
        let words = 30 + 11 * others.len();
        let round = g.spin(None, words, |g| {
            g.op("INHINT", "");
            g.clean();
            g.clock((1, 110));
            for &other in &others {
                g.link(other, (1, 5000));
            }
            g.link(entry, (1, 100));
            if due == Due::Disarmed {
                g.set("SLOT0002 +4", 0);
            }
            if due == Due::Task {
                let later = g.dp((1, 6000));
                g.op("EXTEND", "");
                g.op("DCA", &later);
                g.op("DXCH", "WDUE");
                g.set("WTASK", 1);
            }
            g.overflow("TIME3");
            g.relint();
        });
        let parts: &'static [&'static str] = if due == Due::Task { &["TASKX", "TASKOVER"] } else { &[] };
        g.spans.push(Span {
            probe: Probe::Due(due),
            variant: "",
            after: Some(round),
            from: "T3NEXT".into(),
            to: "T3NEXT".into(),
            parts,
            spin: false,
        });
        g.op("INHINT", "");
        g.clean();
        g.set("WTASK", 0);
        g.set("NEWJOB", 0);
        g.relint();
    }

    // The interpreter: an empty region, then the regions the compiler emits, on operands in
    // unswitched erasable (IVA, IVB), in switched erasable (ISA, ISB, in E4) and in fixed, of each
    // sign and with a lower word of 0 (DMPSUB's branches), storing to each erasable. Only where
    // MAIN's slot has the interpreter's work area.
    if g.size.interpreting {
        interpretive(g);
    }
    aborts(g);

    // The DSKY job's call, made from MAIN: the lights test's end, the monitor's display with no
    // monitor running, and each key of V06 N36 ENTR, one a call. The dsky program tests run
    // pinball's other ways, each checked against the same bound.
    for (variant, word, value) in [
        ("lights test", "TSTDUE", 1),
        ("monitor, none", "MONDUE", 1),
        ("VERB", "KEYQ", 0o21),
        ("V0", "KEYQ", 0o20),
        ("V6", "KEYQ", 0o06),
        ("NOUN", "KEYQ", 0o37),
        ("N3", "KEYQ", 0o03),
        ("N6", "KEYQ", 0o06),
        ("ENTR", "KEYQ", 0o34),
        ("VERB again", "KEYQ", 0o21),
        ("V0 again", "KEYQ", 0o20),
        ("V6 again", "KEYQ", 0o06),
        ("NOUN again", "KEYQ", 0o37),
        ("N4", "KEYQ", 0o04),
        ("N0", "KEYQ", 0o20),
        ("ENTR again", "KEYQ", 0o34),
        ("VERB 37", "KEYQ", 0o21),
        ("V3", "KEYQ", 0o03),
        ("V7", "KEYQ", 0o07),
        ("ENTR 37", "KEYQ", 0o34),
        ("P6", "KEYQ", 0o06),
        ("P4", "KEYQ", 0o04),
        ("ENTR 64", "KEYQ", 0o34),
    ] {
        g.quiet();
        g.room(26);
        g.op("CA", "EBANK");
        g.op("TS", "PSAV");
        g.op("CAF", "EBANK7");
        g.op("TS", "EBANK");
        g.code.push_str("\t\tEBANK=\tKEYQ\n");
        g.set(word, value);
        // A second key waiting, so that each call returns to MAIN (PJMORE) and doesn't end it, and
        // the display slot free, so that each answer is given at once (PJSLOT).
        g.set("KEYN", 2);
        g.set("HVYCNT", 0);
        // The ring from its first word, and the key bucket full.
        g.set("KEYHEAD", 0);
        g.set("KEYDEBT", 0);
        g.op("CAF", "ZERO");
        g.call(Symbol::Pinjkey, variant, &[], &[]);
        g.code.push_str("\t\tEBANK=\tLST1\n");
        g.op("CA", "PSAV");
        g.op("TS", "EBANK");
        // The noun hook's answer: ENTR left V06 N36 waiting on it (and later V06 N40).
        match variant {
            "ENTR" => {
                for (variant, noun) in [("N09", 9), ("N40", 40), ("N36", 36)] {
                    g.quiet();
                    g.set("MPAC", noun);
                    g.op("CAF", "ZERO");
                    g.call(Symbol::Pinstd, variant, &[], &[]);
                }
                g.quiet();
                g.op("CAF", "ZERO");
                g.call(Symbol::Pinshow, "V06 N36", &[], &[]);
            }
            "ENTR again" => {
                g.quiet();
                g.op("CAF", "ZERO");
                g.call(Symbol::Pinnoshw, "V06 N40", &[], &[]);
            }
            _ => {}
        }
    }

    // The hooks' displays, R1 to R3: a decimal and an octal word, a blank, and what was keyed,
    // the last after a load verb (V25) and after another (V06).
    for (register, name) in [(1, "R1"), (2, "R2"), (3, "R3")] {
        let calls = [
            (Symbol::Pinsetd, 0),
            (Symbol::Pinseto, 0),
            (Symbol::Pinblank, 0),
            (Symbol::Pinkeyed, 25),
            (Symbol::Pinkeyed, 6),
        ];
        for (symbol, verb) in calls {
            g.quiet();
            if verb != 0 {
                g.op("CA", "EBANK");
                g.op("TS", "PSAV");
                g.op("CAF", "EBANK7");
                g.op("TS", "EBANK");
                g.code.push_str("\t\tEBANK=\tKEYQ\n");
                g.set("VERBSAVE", -verb);
                g.code.push_str("\t\tEBANK=\tLST1\n");
                g.op("CA", "PSAV");
                g.op("TS", "EBANK");
            }
            g.set("MPAC", register);
            g.set("MPAC +1", 1);
            g.set("MPAC +2", 0);
            g.op("CAF", "ZERO");
            g.call(symbol, name, &[], &[]);
        }
    }
    g.quiet();
    g.op("CAF", "ZERO");
    g.call(Symbol::Opererr, "", &[], &[]);

    // The dialogue ($dsky::flash, $dsky::display): refused with a flash up, or set with the DSKY
    // job (row 2, here in the selected program) started, or already running; then the answer.
    let e7 = |g: &mut Gen, words: &[(&str, i32)]| {
        g.op("CA", "EBANK");
        g.op("TS", "PSAV");
        g.op("CAF", "EBANK7");
        g.op("TS", "EBANK");
        g.code.push_str("\t\tEBANK=\tKEYQ\n");
        for &(word, value) in words {
            g.set(word, value);
        }
        g.code.push_str("\t\tEBANK=\tLST1\n");
        g.op("CA", "PSAV");
        g.op("TS", "EBANK");
    };
    for symbol in [Symbol::Pinflash, Symbol::Pindisp] {
        for (variant, up, word) in [("busy", 1, 0), ("started", 0, 0), ("running", 0, 1)] {
            g.quiet();
            g.room(60);
            g.op("INHINT", "");
            g.set("SELPROG", 2);
            g.set("J0002", word);
            e7(g, &[("CADRSTOR", up), ("NVDUE", 0)]);
            g.relint();
            g.set("MPAC", 6);
            g.set("MPAC +1", 36);
            g.op("CAF", "ZERO");
            g.call(symbol, variant, &[], &[]);
            g.op("INHINT", "");
            e7(g, &[("CADRSTOR", 0), ("NVDUE", 0)]);
            g.set("J0002", 0);
            g.set("NEWJOB", 0);
            g.clean();
            g.relint();
        }
    }
    for (variant, status) in [("V33", 1), ("V34", -1), ("none", 0), ("loaded", -0x4000)] {
        g.quiet();
        g.room(30);
        match status {
            // -0: CS ZERO.
            -0x4000 => {
                g.op("CA", "EBANK");
                g.op("TS", "PSAV");
                g.op("CAF", "EBANK7");
                g.op("TS", "EBANK");
                g.code.push_str("\t\tEBANK=\tKEYQ\n");
                g.op("CS", "ZERO");
                g.op("TS", "LOADSTAT");
                g.code.push_str("\t\tEBANK=\tLST1\n");
                g.op("CA", "PSAV");
                g.op("TS", "EBANK");
            }
            _ => e7(g, &[("LOADSTAT", status)]),
        }
        g.op("CAF", "ZERO");
        g.call(Symbol::Pinansr, variant, &[], &[]);
    }
    e7(g, &[("LOADSTAT", 0), ("KEYN", 0)]);

    // The end, with the list empty: PINJKEY with nothing due ends MAIN, and row 2, started, ends
    // the program at OTHER's `TC ENDOFJOB`.
    g.op("INHINT", "");
    g.clean();
    g.relint();
    g.quiet();
    g.op("CAF", "BIT14");
    g.op("TS", "J0002");
    g.ready();
    let from = g.span(Probe::Leave(Symbol::Pinjkey), "nothing due", "CHJREL", &[]);
    g.spans.push(Span {
        probe: Probe::Leave(Symbol::Endofjob),
        variant: "",
        after: Some(from.clone()),
        from: "OTHER".to_owned(),
        to: "CHJREL".to_owned(),
        parts: &[],
        spin: false,
    });
    g.op("CAF", "ZERO");
    g.line(&from, "TC", "PINJKEY");
    g.end_bank();
}

/// An abort staged with no program to select (ABTSEL +0): what it costs to select one is
/// SELECTP's, added to the abort's (`an_abort_counts_its_select`).
fn staged(g: &mut Gen) {
    for word in ["ABTSEL", "ABTREG", "ABTREG +1", "ABTREG +2"] {
        g.set(word, 0);
    }
}

/// The abort paths and the restart, each of which leaves MAIN, which WRST then sends on: a job's
/// abort ends a row and the scheduler dispatches MAIN, at its start; a task's comes back to MAIN's
/// spin; a restart resumes MAIN at its start. Each ending root's entry is last on the timer list, so
/// the abort walks the whole list to take it off. A whole-program abort (ABTGO with no root running,
/// only in PROGINIT) goes to ENEMA, as BAILOUT does, with less on the way.
fn aborts(g: &mut Gen) {
    // A job's: row 2's, while MAIN runs. With row 2's wake entry after every other.
    let ending = Entry::Wake(2);
    let others = g.others(&[ending]);
    g.quiet();
    g.room(40 + 9 * (others.len() + 1));
    g.op("INHINT", "");
    g.clean();
    for &entry in &others {
        g.link(entry, (1, 5000));
    }
    g.link(ending, (1, 6000));
    // MAIN's wake on the list but disarmed: the scheduler runs MAIN next.
    g.set("SLOT0001 +4", 0);
    staged(g);
    g.set("RUNROOT", 2);
    g.op("CAF", "BIT14");
    g.op("TS", "J0001");
    g.set("WRST", 1);
    let from = g.span(Probe::Leave(Symbol::Abtgo), "a job", "CHJREL", &[]);
    g.line(&from, "TC", "ABTGO");
    g.end_bank();

    g.bank += 1;
    g.begin_bank();
    g.line("PHASE3", "INDEX", "WRST");
    g.op("TCF", "P3TAB -1");
    let steps = ["P3A", "P3B", "P3C", "P3D", "P3E"];
    for (i, step) in steps.iter().enumerate() {
        g.line(if i == 0 { "P3TAB" } else { "" }, "TCF", step);
    }

    // A task's: task 1's, from its run in T3RUPT, which puts its entry back on the list after every
    // other first (TASKXAB).
    g.line("P3A", "NOOP", "");
    let ending = Entry::Task(1);
    let others = g.others(&[ending]);
    let round = g.spin(None, 50 + 11 * others.len(), |g| {
        g.op("INHINT", "");
        g.clean();
        g.clock((1, 110));
        for &other in &others {
            g.link(other, (1, 5000));
        }
        g.link(ending, (1, 100));
        let later = g.dp((1, 6000));
        g.op("EXTEND", "");
        g.op("DCA", &later);
        g.op("DXCH", "WDUE");
        staged(g);
        g.set("WTASK", -1);
        g.overflow("TIME3");
        g.relint();
    });
    g.spans.push(Span {
        probe: Probe::Leave(Symbol::Abtgo),
        variant: "a task",
        after: Some(round),
        from: "TASKXAG".into(),
        to: "TASKOVER".into(),
        parts: &[],
        spin: false,
    });
    g.op("INHINT", "");
    g.clean();
    g.set("WTASK", 0);
    g.set("NEWJOB", 0);
    g.relint();

    // `goto restart`, with FAILREG's words full up to each count: BAILOUT records the code and
    // restarts, to RSTHW (the rest is the restart's).
    let fills: [(&str, &'static str, usize); 4] = [
        ("", "0 full", 0),
        ("P3B", "1 full", 1),
        ("P3C", "2 full", 2),
        ("P3D", "3 full", 3),
    ];
    for (wrst, (label, variant, full)) in (2..).zip(fills) {
        if !label.is_empty() {
            g.line(label, "NOOP", "");
        }
        g.quiet();
        g.room(30);
        g.op("INHINT", "");
        for (i, word) in ["FAILREG", "FAILREG +1", "FAILREG +2"].into_iter().enumerate() {
            g.set(word, if i < full { 1234 } else { 0 });
        }
        g.set("WRST", wrst);
        let from = g.span(Probe::Leave(Symbol::Bailout), variant, "RSTHW", &[]);
        g.line(&from, "TC", "BAILOUT");
        g.op("OCT", "1234");
    }

    // Back to no alarm, and on to the end.
    g.line("P3E", "INHINT", "");
    for word in ["WRST", "FAILREG", "FAILREG +1", "FAILREG +2"] {
        g.set(word, 0);
    }
    g.relint();
}

/// The interpreter's regions, in MAIN.
fn interpretive(g: &mut Gen) {
    g.quiet();
    g.call(Symbol::Intpret, "empty", &["EXIT".into()], &[]);
    let values: [(&'static str, Dp, Dp); 4] = [
        ("+ +", (5000, 7000), (3000, 9000)),
        ("+ -", (5000, 7000), (-3000, -9000)),
        ("- -", (-5000, -7000), (-3000, -9000)),
        ("lower 0", (5000, 0), (3000, 0)),
    ];
    for (variant, a, b) in values {
        g.quiet();
        g.room(30);
        g.al(a);
        g.op("DXCH", "IVA");
        g.al(b);
        g.op("DXCH", "IVB");
        g.op("TC", Symbol::Intpret.name());
        for line in ["DLOAD", "IVA", "STORE\tISA", "DLOAD", "IVB", "STORE\tISB", "EXIT"] {
            g.op("", line);
        }
        let (fa, fb) = (g.dp(a), g.dp(b));
        for (place, x, y) in [
            ("e e", "IVA", "IVB"),
            ("e f", "IVA", fb.as_str()),
            ("f e", fa.as_str(), "IVB"),
            ("f f", fa.as_str(), fb.as_str()),
            ("s s", "ISA", "ISB"),
            ("s e", "ISA", "IVB"),
        ] {
            g.room(40);
            let variant: &'static str = Box::leak(format!("{variant}, {place}").into_boxed_str());
            let (x, y) = (x.to_string(), y.to_string());
            g.region(&["DLOAD"], variant, &["DLOAD".into(), x.clone(), "EXIT".into()]);
            for out in ["IOUT", "ISOUT"] {
                let store = format!("STORE\t{out}");
                g.region(
                    &["DLOAD", "STORE"],
                    variant,
                    &["DLOAD".into(), x.clone(), store.clone(), "EXIT".into()],
                );
                g.region(
                    &["DLOAD", "DMP", "STORE"],
                    variant,
                    &["DLOAD\tDMP".into(), x.clone(), y.clone(), store, "EXIT".into()],
                );
            }
        }
    }
    // DDV's paths: a zero dividend, divisors with a zero upper word (BUFZERO) and with ±1 (13
    // normalising shifts), major parts equal (MAXDV), the negations, and overflows.
    let divisions: [(&'static str, Dp, Dp); 16] = [
        ("zero", (0, 0), (8000, 100)),
        ("small", (0, 2), (0, 3)),
        ("small - +", (0, -2), (0, 3)),
        ("small - -", (0, -2), (0, -3)),
        ("small + -", (0, 2), (0, -3)),
        ("one", (0, 16383), (1, 0)),
        ("one - -", (0, -16383), (-1, 0)),
        ("near one", (1, 0), (1, 1)),
        ("near one - -", (-1, -3), (-1, -5)),
        ("near one + -", (1, 3), (-1, -5)),
        ("mid", (5000, 7000), (9000, 3000)),
        ("mid - +", (-5000, -7000), (9000, 3000)),
        ("major", (8000, 16000), (8000, 16383)),
        ("major - -", (-8000, -16000), (-8000, -16383)),
        ("over", (9000, 0), (5000, 0)),
        ("by zero", (5000, 0), (0, 0)),
    ];
    for (case, a, b) in divisions {
        g.quiet();
        g.room(30);
        g.al(a);
        g.op("DXCH", "IVA");
        g.al(b);
        g.op("DXCH", "IVB");
        g.op("TC", Symbol::Intpret.name());
        for line in ["DLOAD", "IVA", "STORE\tISA", "DLOAD", "IVB", "STORE\tISB", "EXIT"] {
            g.op("", line);
        }
        let (fa, fb) = (g.dp(a), g.dp(b));
        for (place, x, y, out) in [
            ("e e", "IVA", "IVB", "IOUT"),
            ("s s", "ISA", "ISB", "ISOUT"),
            ("f f", fa.as_str(), fb.as_str(), "ISOUT"),
        ] {
            g.room(40);
            let variant: &'static str = Box::leak(format!("{case}, {place}").into_boxed_str());
            g.region(
                &["DLOAD", "DDV", "STORE"],
                variant,
                &[
                    "DLOAD\tDDV".into(),
                    x.into(),
                    y.into(),
                    format!("STORE\t{out}"),
                    "EXIT".into(),
                ],
            );
        }
    }
    // DOT's paths: DMPSUB's for each product, the first two products' sum overflowing (TS
    // OVFIND), the whole sum's (OVERFLOW, and SETOVF2 when it stays out), and both.
    let dots: [(&'static str, [Dp; 3], [Dp; 3]); 8] = [
        ("zero", [(0, 0); 3], [(0, 0); 3]),
        (
            "small",
            [(1000, 1000), (2000, 2000), (-3000, -3000)],
            [(4000, 4000), (-5000, -5000), (6000, 6000)],
        ),
        ("lower 0", [(5000, 0); 3], [(3000, 0); 3]),
        ("x+y over", [(12000, 0); 3], [(12000, 0), (12000, 0), (-12000, 0)]),
        ("total over", [(10362, 0); 3], [(10362, 0); 3]),
        ("both over", [(12000, 0); 3], [(12000, 0); 3]),
        ("both over -", [(12000, 0); 3], [(-12000, -1); 3]),
        ("far over", [(16000, 0); 3], [(16000, 0); 3]),
    ];
    for (case, a, b) in dots {
        g.quiet();
        g.room(40);
        for (k, (a, b)) in a.into_iter().zip(b).enumerate() {
            g.al(a);
            g.op("DXCH", &format!("IVX +{}D", 2 * k));
            g.al(b);
            g.op("DXCH", &format!("IVY +{}D", 2 * k));
        }
        g.op("TC", Symbol::Intpret.name());
        for line in ["VLOAD", "IVX", "STORE\tISVX", "VLOAD", "IVY", "STORE\tISVY", "EXIT"] {
            g.op("", line);
        }
        let vector = |g: &mut Gen, v: [Dp; 3]| {
            let words: Vec<String> = v.iter().map(|(hi, lo)| format!("DEC\t{hi}\n\t\tDEC\t{lo}")).collect();
            g.constant(words.join("\n\t\t"))
        };
        for place in ["e e", "s s", "f f"] {
            // The constants after the room for them, in the bank of the code that reads them.
            g.room(40);
            let (x, y, out) = match place {
                "e e" => ("IVX".to_string(), "IVY".to_string(), "IOUT"),
                "s s" => ("ISVX".to_string(), "ISVY".to_string(), "ISOUT"),
                _ => (vector(g, a), vector(g, b), "ISOUT"),
            };
            let (x, y) = (x.as_str(), y.as_str());
            let variant: &'static str = Box::leak(format!("{case}, {place}").into_boxed_str());
            g.region(&["VLOAD"], variant, &["VLOAD".into(), x.into(), "EXIT".into()]);
            g.region(
                &["VLOAD", "DOT", "STORE"],
                variant,
                &[
                    "VLOAD\tDOT".into(),
                    x.into(),
                    y.into(),
                    format!("STORE\t{out}"),
                    "EXIT".into(),
                ],
            );
        }
    }
    // VXV's paths: DMPSUB's for each product, and each component's difference overflowing
    // (OVERFLWZ, OVERFLWY, and ENDVXV's SETOVF for x), one at a time and two together (three
    // can't: each needs its products of opposite signs, and the six signs can't all be so).
    let crosses: [(&'static str, [Dp; 3], [Dp; 3]); 8] = [
        ("zero", [(0, 0); 3], [(0, 0); 3]),
        (
            "small",
            [(1000, 1000), (2000, 2000), (-3000, -3000)],
            [(4000, 4000), (-5000, -5000), (6000, 6000)],
        ),
        ("z over", [(12000, 0), (-12000, 0), (0, 0)], [(12000, 0), (12000, 0), (0, 0)]),
        ("y over", [(12000, 0), (0, 0), (12000, 0)], [(-12000, 0), (0, 0), (12000, 0)]),
        ("x over", [(0, 0), (12000, 0), (12000, 0)], [(0, 0), (-12000, 0), (12000, 0)]),
        (
            "z y over",
            [(16000, 0), (-16000, 0), (16000, 0)],
            [(16000, 0), (16000, 0), (-16000, 0)],
        ),
        (
            "z x over -",
            [(16000, 16000), (-16000, -16000), (16000, 16000)],
            [(-16000, -16000), (-16000, -16000), (-16000, -16000)],
        ),
        (
            "y x over",
            [(16000, 0), (16000, 0), (16000, 0)],
            [(16000, 0), (16000, 0), (-16000, 0)],
        ),
    ];
    for (case, a, b) in crosses {
        g.quiet();
        g.room(40);
        for (k, (a, b)) in a.into_iter().zip(b).enumerate() {
            g.al(a);
            g.op("DXCH", &format!("IVX +{}D", 2 * k));
            g.al(b);
            g.op("DXCH", &format!("IVY +{}D", 2 * k));
        }
        g.op("TC", Symbol::Intpret.name());
        for line in ["VLOAD", "IVX", "STORE\tISVX", "VLOAD", "IVY", "STORE\tISVY", "EXIT"] {
            g.op("", line);
        }
        let vector = |g: &mut Gen, v: [Dp; 3]| {
            let words: Vec<String> = v.iter().map(|(hi, lo)| format!("DEC\t{hi}\n\t\tDEC\t{lo}")).collect();
            g.constant(words.join("\n\t\t"))
        };
        for place in ["e e", "s s", "f f"] {
            // The constants after the room for them, in the bank of the code that reads them.
            g.room(40);
            let (x, y, out) = match place {
                "e e" => ("IVX".to_string(), "IVY".to_string(), "IVOUT"),
                "s s" => ("ISVX".to_string(), "ISVY".to_string(), "ISVOUT"),
                _ => (vector(g, a), vector(g, b), "ISVOUT"),
            };
            let (x, y) = (x.as_str(), y.as_str());
            let variant: &'static str = Box::leak(format!("{case}, {place}").into_boxed_str());
            g.region(
                &["VLOAD", "VSTORE"],
                variant,
                &["VLOAD".into(), x.into(), format!("STORE\t{out}"), "EXIT".into()],
            );
            g.region(
                &["VLOAD", "VXV", "VSTORE"],
                variant,
                &[
                    "VLOAD\tVXV".into(),
                    x.into(),
                    y.into(),
                    format!("STORE\t{out}"),
                    "EXIT".into(),
                ],
            );
        }
    }
    // MXV's and VXM's paths: three DOTs, none overflowing, then the first's sum overflowing, and
    // all three through DOT's dearest path. Each reads from switched erasable, the dearest place:
    // the debugger has room for only so many breakpoints.
    let big = [(12000, 12000), (12000, 12000), (0, 0)];
    let none = [(0, 0); 3];
    type Mat = [[Dp; 3]; 3];
    let mats: [(&'static str, Mat, [Dp; 3]); 3] = [
        (
            "small",
            [
                [(1000, 1000), (2000, 2000), (-3000, -3000)],
                [(4000, 4000), (-5000, -5000), (6000, 6000)],
                [(-7000, -7000), (8000, 8000), (9000, 9000)],
            ],
            [(4000, 4000), (-5000, -5000), (6000, 6000)],
        ),
        ("x over", [big, none, none], big),
        // DOT's dearest case ("far over": the whole sum overflowing, and staying out) in each.
        ("all over", [[(16000, 0); 3]; 3], [(16000, 0); 3]),
    ];
    for (case, m, v) in mats {
        g.quiet();
        g.room(60);
        for (r, row) in m.into_iter().enumerate() {
            for (k, w) in row.into_iter().enumerate() {
                g.al(w);
                g.op("DXCH", &format!("IM +{}D", 6 * r + 2 * k));
            }
        }
        for (k, w) in v.into_iter().enumerate() {
            g.al(w);
            g.op("DXCH", &format!("IVX +{}D", 2 * k));
        }
        g.op("TC", Symbol::Intpret.name());
        for line in [
            "VLOAD",
            "IVX",
            "STORE\tISVX",
            "VLOAD",
            "IM",
            "STORE\tISM",
            "VLOAD",
            "IM +6",
            "STORE\tISM +6",
            "VLOAD",
            "IM +12",
            "STORE\tISM +12",
            "EXIT",
        ] {
            g.op("", line);
        }
        g.room(40);
        for (op, ops) in [("MXV", &["VLOAD", "MXV", "VSTORE"]), ("VXM", &["VLOAD", "VXM", "VSTORE"])] {
            let lines = [
                format!("VLOAD\t{op}"),
                "ISVX".into(),
                "ISM".into(),
                "STORE\tISVOUT".into(),
                "EXIT".into(),
            ];
            g.region(ops, case, &lines);
        }
    }
    // VAD's and VSU's paths: each component's sum overflowing (OVERFLWY, OVERFLWZ and ENDVXV's
    // SETOVF for x), up or down, and all three together.
    let sums: [(&'static str, [Dp; 3], [Dp; 3]); 9] = [
        ("zero", [(0, 0); 3], [(0, 0); 3]),
        (
            "small",
            [(1000, 1000), (2000, -2000), (-3000, -3000)],
            [(4000, 4000), (-5000, -5000), (6000, 6000)],
        ),
        ("x over", [(12000, 0), (0, 0), (0, 0)], [(12000, 0), (0, 0), (0, 0)]),
        ("y over", [(0, 0), (12000, 0), (0, 0)], [(0, 0), (12000, 0), (0, 0)]),
        ("z over", [(0, 0), (0, 0), (12000, 0)], [(0, 0), (0, 0), (12000, 0)]),
        ("all over", [(12000, 5); 3], [(12000, 5); 3]),
        ("all over -", [(-12000, -5); 3], [(-12000, -5); 3]),
        // Each lower word's sum carrying too (the differential test's vec_sum seed 0).
        (
            "carry over -",
            [(-14395, -10383), (-15713, -10434), (-14803, -14298)],
            [(-14977, -7831), (-16273, -13766), (-16095, -6817)],
        ),
        (
            "carry over",
            [(14395, 10383), (15713, 10434), (14803, 14298)],
            [(14977, 7831), (16273, 13766), (16095, 6817)],
        ),
    ];
    // VXSC's paths: VROUND's for each component, not rounding, rounding, and rounding with a carry
    // into the upper word (found with agc::interp's model), with the scalar's sign each way.
    let scales: [(&'static str, [Dp; 3], Dp); 6] = [
        ("zero", [(0, 0); 3], (0, 0)),
        ("no round", [(0, 1), (0, 2), (0, -3)], (0, 1)),
        ("round", [(1000, 1000), (2000, -2000), (-3000, -3000)], (4000, 4000)),
        ("carry", [(14213, 16279); 3], (10183, 13305)),
        ("carry -", [(9005, 11141); 3], (-11346, -15578)),
        ("carry - -", [(-15514, -16159); 3], (-14985, -14018)),
    ];
    let vector = |g: &mut Gen, v: [Dp; 3]| {
        let words: Vec<String> = v.iter().map(|(hi, lo)| format!("DEC\t{hi}\n\t\tDEC\t{lo}")).collect();
        g.constant(words.join("\n\t\t"))
    };
    // VSU's cases subtract what VAD's add, so that each overflows the same way.
    let minus = |v: [Dp; 3]| v.map(|(hi, lo)| (-hi, -lo));
    let sums = sums
        .into_iter()
        .flat_map(|(case, a, b)| [(case, a, b, "VAD"), (case, a, minus(b), "VSU")]);
    let scales = scales.map(|(case, a, s)| (case, a, [s, (0, 0), (0, 0)], "VXSC"));
    for (case, a, b, op) in sums.chain(scales) {
        g.quiet();
        g.room(40);
        for (k, (a, b)) in a.into_iter().zip(b).enumerate() {
            g.al(a);
            g.op("DXCH", &format!("IVX +{}D", 2 * k));
            g.al(b);
            g.op("DXCH", &format!("IVY +{}D", 2 * k));
        }
        g.op("TC", Symbol::Intpret.name());
        for line in ["VLOAD", "IVX", "STORE\tISVX", "VLOAD", "IVY", "STORE\tISVY", "EXIT"] {
            g.op("", line);
        }
        for place in ["e e", "s s", "f f"] {
            g.room(40);
            let (x, y, out) = match place {
                "e e" => ("IVX".to_string(), "IVY".to_string(), "IVOUT"),
                "s s" => ("ISVX".to_string(), "ISVY".to_string(), "ISVOUT"),
                _ => (vector(g, a), if op == "VXSC" { g.dp(b[0]) } else { vector(g, b) }, "ISVOUT"),
            };
            let variant: &'static str = Box::leak(format!("{case}, {place}").into_boxed_str());
            let probe: &'static [&'static str] = Box::leak(vec!["VLOAD", op, "VSTORE"].into_boxed_slice());
            g.region(
                probe,
                variant,
                &[
                    format!("VLOAD\t{op}"),
                    x.clone(),
                    y.clone(),
                    format!("STORE\t{out}"),
                    "EXIT".into(),
                ],
            );
            // As the compiler emits a sum: RTB VAGREE after it, starting its own op word.
            if op != "VXSC" {
                let probe: &'static [&'static str] = Box::leak(vec!["VLOAD", op, "RTB", "VSTORE"].into_boxed_slice());
                g.region(
                    probe,
                    variant,
                    &[
                        format!("VLOAD\t{op}"),
                        x,
                        y,
                        "RTB".into(),
                        "VAGREE".into(),
                        format!("STORE\t{out}"),
                        "EXIT".into(),
                    ],
                );
            }
        }
    }
    // RTB VAGREE on each of AGREE's paths, the same in all three components: words that agree
    // of either sign, a zero upper word, and an upper word of either sign with a lower word of the
    // other. RTB starts its own op word, after a VAD of zero, as the compiler emits it after an op
    // pair: that costs more than RTB as a pair's second op.
    let agrees: [(&'static str, Dp); 5] = [
        ("+ +", (5, 7)),
        ("- -", (-5, -7)),
        ("0 +", (0, 7)),
        ("+ -", (5, -7)),
        ("- +", (-5, 7)),
    ];
    for (case, value) in agrees {
        g.room(40);
        for k in 0..3 {
            g.al(value);
            g.op("DXCH", &format!("MPAC +{}D", [0, 3, 5][k]));
        }
        g.call(Symbol::Vagree, case, &[], &[]);
        for k in 0..3 {
            g.al(value);
            g.op("DXCH", &format!("IVX +{}D", 2 * k));
            g.al((0, 0));
            g.op("DXCH", &format!("IVY +{}D", 2 * k));
        }
        g.region(
            &["VLOAD", "VAD", "RTB", "VSTORE"],
            case,
            &[
                "VLOAD\tVAD".into(),
                "IVX".into(),
                "IVY".into(),
                "RTB".into(),
                "VAGREE".into(),
                "STORE\tIVOUT".into(),
                "EXIT".into(),
            ],
        );
    }
    // ABVAL's paths: SQRT's for each size of the sum of the squares, by its leading bit, so that
    // each number of normalizing shifts, of zero words (one or two) and of GENSCR's shifts is
    // taken; a zero vector; FIXROOT's, a root rounding past the largest `dp`; and an overflow.
    // The vector's place changes only VLOAD's cost, so each case reads it from switched erasable,
    // the dearest, and only the first two from the others too: the debugger has room for only so
    // many breakpoints.
    let dp = |units: i64| ((units >> 14) as i32, (units & 0o37777) as i32);
    let mut lengths: Vec<(String, [Dp; 3])> = vec![
        ("zero".into(), [(0, 0); 3]),
        ("fixroot".into(), [(16383, 16383), (0, 0), (0, 0)]),
        ("over".into(), [(12000, 0), (12000, 0), (0, 0)]),
        ("over -".into(), [(-16000, -5), (-16000, -5), (-16000, -5)]),
    ];
    for bit in 0..28 {
        let units = 1i64 << bit;
        lengths.push((format!("2^{bit}"), [dp(units), (0, 0), (0, 0)]));
        let (hi, lo) = dp(units | ((units - 1) / 3));
        lengths.push((format!("-2^{bit} 3"), [(-hi, -lo), dp(units / 2), (hi, lo)]));
    }
    // Around the dearest, the smallest vectors whose squares don't drop to zero: other low bits.
    for (k, units) in [0o200, 0o277, 0o377, 0o252, 0o525, 0o777, 0o1777].into_iter().enumerate() {
        lengths.push((format!("small {k}"), [dp(units), dp(units / 3), dp(units / 5)]));
        lengths.push((format!("small {k} -"), [dp(-units), (0, 0), dp(units / 7)]));
    }
    for (i, (case, v)) in lengths.into_iter().enumerate() {
        g.room(40);
        for (k, value) in v.into_iter().enumerate() {
            g.al(value);
            g.op("DXCH", &format!("IVX +{}D", 2 * k));
        }
        g.op("TC", Symbol::Intpret.name());
        for line in ["VLOAD", "IVX", "STORE\tISVX", "EXIT"] {
            g.op("", line);
        }
        let words: Vec<String> = v.iter().map(|(hi, lo)| format!("DEC\t{hi}\n\t\tDEC\t{lo}")).collect();
        let constant = g.constant(words.join("\n\t\t"));
        let places: &[&str] = if i < 2 { &["e", "s", "f"] } else { &["s"] };
        for &place in places {
            g.quiet();
            g.room(40);
            let (x, out) = match place {
                "e" => ("IVX".to_string(), "IOUT"),
                "s" => ("ISVX".to_string(), "ISOUT"),
                _ => (constant.clone(), "ISOUT"),
            };
            let variant: &'static str = Box::leak(format!("{case}, {place}").into_boxed_str());
            g.region(
                &["VLOAD", "ABVAL", "STORE"],
                variant,
                &["VLOAD\tABVAL".into(), x, format!("STORE\t{out}"), "EXIT".into()],
            );
        }
    }
    // UNIT's paths: SQRT's for each size of the root, by the sum of the squares' leading bit,
    // so that each of the divisions' prologues (none, SMALL's, n = 14's and the left shifts) is
    // taken, with components of each sign and zero; a zero vector and one too small, which fail
    // at the root; and an overflow. As the compiler emits it: RTB VAGREE after it, then STORE,
    // the vector read from switched erasable.
    let mut units: Vec<(String, [Dp; 3])> = vec![
        ("zero".into(), [(0, 0); 3]),
        ("tiny".into(), [(0, 1), (0, -1), (0, 0)]),
        ("over -".into(), [(-16000, -5), (-16000, -5), (-16000, -5)]),
        ("posmax".into(), [(16383, 16383), (0, 0), (0, 0)]),
    ];
    // The debugger has room for only so many breakpoints: a few sizes alone, a component's
    // leading bit 12 to 27 (smaller ones fail at the root, as the zero vector does), and a few
    // with all three components negative, the dearest: each takes UNITDV's `DCS`.
    for bit in [12, 18, 24, 27] {
        units.push((format!("2^{bit}"), [dp(1i64 << bit), (0, 0), (0, 0)]));
    }
    for bit in [8, 14, 20, 26] {
        let units_of = 1i64 << bit;
        let (hi, lo) = dp(units_of | ((units_of - 1) / 3));
        units.push((format!("-2^{bit} 3"), [(-hi, -lo), dp(-units_of / 2), (-hi, -lo)]));
    }
    for (case, v) in units {
        g.room(40);
        for (k, value) in v.into_iter().enumerate() {
            g.al(value);
            g.op("DXCH", &format!("IVX +{}D", 2 * k));
        }
        g.op("TC", Symbol::Intpret.name());
        for line in ["VLOAD", "IVX", "STORE\tISVX", "EXIT"] {
            g.op("", line);
        }
        g.quiet();
        g.room(40);
        let variant: &'static str = Box::leak(format!("{case}, s").into_boxed_str());
        g.region(
            &["VLOAD", "UNIT", "RTB", "VSTORE"],
            variant,
            &[
                "VLOAD\tUNIT".into(),
                "ISVX".into(),
                "RTB".into(),
                "VAGREE".into(),
                "STORE\tISVOUT".into(),
                "EXIT".into(),
            ],
        );
    }
}

/// When MAIN, the first row, interprets, its slot has the interpreter's work area; the others' are
/// a basic-code job's.
fn slot_words(size: Size, row: usize) -> usize {
    if row == 1 && size.interpreting { 59 } else { 6 }
}

/// The measuring program at `size`: the template, filled as `compiler::emit` fills it.
fn program(size: Size) -> (String, Vec<Span>) {
    let Size { jobs, tasks, .. } = size;
    let erase = |words: usize| match words {
        1 => "ERASE".to_string(),
        n => format!("ERASE\t+{}D", n - 1),
    };
    let mut words = String::new();
    writeln!(words, "JWORD\t\t{}", erase(jobs)).unwrap();
    for row in 1..=jobs {
        writeln!(words, "J{row:04}\t\tEQUALS\tJWORD +{}D", row - 1).unwrap();
    }
    writeln!(words, "JSAVE\t\t{}", erase(jobs + 1)).unwrap();
    writeln!(words, "JCOUNT\t\t{}", erase(jobs)).unwrap();
    for row in 1..=jobs {
        writeln!(words, "SLOT{row:04}\t{}", erase(slot_words(size, row))).unwrap();
    }
    for row in 1..=tasks {
        writeln!(words, "TSK{row:04}\t\t{}", erase(5)).unwrap();
    }
    writeln!(words, "TSKT5\t\t{}", erase(5)).unwrap();
    let nselw = (jobs + tasks).div_ceil(14).max(1);
    writeln!(words, "SELTODO\t\t{}", erase(nselw)).unwrap();
    writeln!(words, "SELSTOP\t\t{}", erase(nselw)).unwrap();
    writeln!(words, "RDYW\t\tERASE").unwrap();
    for (name, n) in [
        ("STEP", 1),
        ("IVA", 2),
        ("IVB", 2),
        ("IOUT", 2),
        ("IVX", 6),
        ("IVY", 6),
        ("IVOUT", 6),
        ("IM", 18),
        ("WDUE", 2),
        ("WARM", 1),
        ("WENT", 1),
        ("WQ", 1),
        ("CLNQ", 1),
        ("RDQ", 1),
        ("WCNT", 1),
        ("WTASK", 1),
        ("WRST", 1),
        ("PSAV", 1),
    ] {
        writeln!(words, "{name}\t\t{}", erase(n)).unwrap();
    }

    let mut tables = String::from("DSKYROW\t\tDEC\t2\nJOBTAB\t\tEQUALS\n");
    for row in 1..=jobs {
        let (points, table) = if row == 1 { (2, "R0001") } else { (1, "ROTHER") };
        writeln!(
            tables,
            "\t\tADRES\tSLOT{row:04}\n\t\tDEC\t{points}\n\t\tCADR\t{table}\n\t\tDEC\t{}",
            slot_words(size, row)
        )
        .unwrap();
    }
    let column = |out: &mut String, label: &str, rows: usize, word: &str| {
        for row in 1..=rows {
            let label = if row == 1 { label } else { "" };
            writeln!(out, "{label}\t\t{word}").unwrap();
        }
    };
    // Every job has the same priority, so the rows rank in order: row R's ready bit is 2^(R - 1).
    for row in 1..=jobs {
        let label = if row == 1 { "RDYMASK" } else { "" };
        writeln!(tables, "{label}\t\tOCT\t{:05o}", 1 << (row - 1)).unwrap();
    }
    // Every row continues on an error, so CHKFAIL returns.
    column(&mut tables, "JOBPOL", jobs, "DEC\t1");
    for row in 1..=tasks {
        let label = if row == 1 { "TASKTAB" } else { "" };
        writeln!(tables, "{label}\t\t2CADR\tTASKX\n\t\tADRES\tTSK{row:04}").unwrap();
    }
    // The T5 task's row, in the interpreting sizes, past the others so that no scenario of theirs
    // meets it: T5RUPT runs it while its entry is armed.
    // With none, T5ROW is past every row and T5LAST -1 (emit.rs).
    let last = if size.interpreting { 0 } else { -1 };
    if size.interpreting {
        writeln!(tables, "\t\t2CADR\tT5TASK\n\t\tADRES\tTSKT5").unwrap();
    }
    column(&mut tables, "TASKPOL", tasks, "DEC\t1");
    writeln!(
        tables,
        "T5ROW\t\tDEC\t{}\nT5LAST\t\tDEC\t{last}\nT5SET\t\tOCT\t37766",
        tasks + 1
    )
    .unwrap();
    // P00, P01 with every task and P02 with every job.
    tables.push_str("PROGNUM\t\tDEC\t0\n\t\tDEC\t1\n\t\tDEC\t2\n");
    tables.push_str("PROGBIT\t\tOCT\t0\n\t\tOCT\t1\n\t\tOCT\t2\n");
    tables.push_str("PROGABT\t\tDEC\t0\n\t\tDEC\t0\n\t\tDEC\t0\n");
    column(&mut tables, "JOBPRGS", jobs, "OCT\t2");
    column(&mut tables, "TASKPRGS", tasks, "OCT\t1");
    if size.interpreting {
        tables.push_str("\t\tOCT\t1\n"); // The T5 task's row, in P01 too.
    }
    column(&mut tables, "TASKPER", tasks, "DEC\t1");
    if size.interpreting {
        tables.push_str("\t\tDEC\t1\n");
    }
    // The select's masks: row R in word R / 14 at BIT(14 - R MOD 14), the jobs' rows first.
    let mask = |rows: std::ops::Range<usize>| {
        let mut words = vec![0u16; nselw];
        for r in rows {
            words[r / 14] |= 1 << (13 - r % 14);
        }
        words
    };
    let listed = [mask(0..0), mask(jobs..jobs + tasks), mask(0..jobs)];
    for (i, word) in mask(0..jobs + tasks).iter().enumerate() {
        writeln!(tables, "{}\t\tOCT\t{word:05o}", if i == 0 { "SELALL" } else { "" }).unwrap();
    }
    for (i, word) in listed.iter().flatten().enumerate() {
        writeln!(tables, "{}\t\tOCT\t{word:05o}", if i == 0 { "LISTED" } else { "" }).unwrap();
    }

    let mut g = Gen::new(size);
    g.code.push_str("\t\tEBANK=\tLST1\n");
    g.line("R0001", "2CADR", "MAIN");
    g.op("2CADR", "RGARM");
    g.line("ROTHER", "2CADR", "OTHER");
    g.line("PROGINIT", "CAF", "ZERO");
    g.op("TS", "STEP");
    g.op("TCF", "SWRETURN");
    g.line("OTHER", "TC", "ENDOFJOB");
    // A task ends, or with WTASK set stays armed and goes back on the list at WDUE, or with WTASK
    // at -1 goes back on the list at WDUE, last, and aborts (the abort walks the list for it).
    g.line("TASKX", "CCS", "WTASK");
    g.op("TCF", "TASKXON");
    g.op("TCF", "TASKEND");
    g.op("TCF", "TASKXAB");
    g.op("TCF", "TASKEND");
    g.line("TASKXAB", "CA", "T3ENTRY");
    let mkent = g.helper("MKENT");
    g.op("TC", &mkent);
    g.line("TASKXAG", "TC", "ABTGO");
    g.line("TASKXON", "EXTEND", "");
    g.op("DCA", "WDUE");
    g.op("INDEX", "T3ENTRY");
    g.op("DXCH", "0");
    g.op("TCF", "TASKOVER");
    g.line("T5TASK", "TCF", "T5OVER");
    g.line("SAVRTN", "TCF", "SWRETURN");
    scenarios(&mut g);

    let source = compiler::emit::TEMPLATE
        .replace("{njobs}", &jobs.to_string())
        .replace("{ntasks}", &tasks.to_string())
        .replace("{nprogs}", "3")
        .replace("{nselw}", &nselw.to_string())
        .replace("{ready_table}", &compiler::emit::ready_table(&(1..=jobs as u16).collect::<Vec<_>>()))
        .replace("{downlist}", &compiler::emit::downlist(&[]))
        .replace("{pad_words}", "")
        .replace("{test_words}", "")
        .replace("{job_words}", &words)
        .replace(
            "{data}",
            "\n\t\tSETLOC\t2000\nISA\t\tERASE\t+1\nISB\t\tERASE\t+1\nISOUT\t\tERASE\t+1\nISVX\t\tERASE\t+5\nISVY\t\tERASE\t+5\nISVOUT\t\tERASE\t+5\nISM\t\tERASE\t+17\n",
        )
        .replace("{job_tables}", &tables)
        .replace("{code}", &g.code)
        .replace("{vagree}", compiler::emit::VAGREE)
        .replace("{spsin}", compiler::emit::SPSIN)
        .replace("{spsin_erasable}", compiler::emit::SPSIN_ERASABLE);
    (source, g.spans)
}

/// Every span of every size, measured: `None` when the tools are missing and
/// `MOONSHOT_SKIP_AGC=1` is set. The sizes run at once, a yaAGC each.
fn measure() -> Option<BTreeMap<Size, Vec<Measured>>> {
    let toolchain = match Toolchain::locate() {
        Ok(toolchain) => toolchain,
        Err(_) if std::env::var_os(SKIP_AGC_ENV).is_some_and(|v| v == "1") => return None,
        Err(e) => panic!("{e:#}\n\nTo skip the tests that need yaAGC, set {SKIP_AGC_ENV}=1."),
    };
    let all = std::thread::scope(|scope| {
        let runs: Vec<_> = SIZES
            .map(|size| {
                let toolchain = &toolchain;
                scope.spawn(move || (size, measure_size(toolchain, size)))
            })
            .into_iter()
            .collect();
        runs.into_iter()
            .map(|run| run.join().unwrap_or_else(|e| std::panic::resume_unwind(e)))
            .collect()
    });
    Some(all)
}

/// Every span of one size, measured in one run.
fn measure_size(toolchain: &Toolchain, size: Size) -> Vec<Measured> {
    let oracle = YaAgc::new(toolchain.clone());
    let name = format!(
        "costs-{}-{}{}",
        size.jobs,
        size.tasks,
        if size.interpreting { "-i" } else { "" }
    );
    let (source, spans) = program(size);
    let mut dir = WorkDir::new(&name).unwrap();
    let rope = toolchain
        .assemble(&source, &dir, &name)
        .unwrap_or_else(|e| panic!("{e:#}\n(files kept in {})", dir.keep().display()));
    let mut labels: Vec<&str> = vec!["CHJREL", "NOQRSM", "T4RUPT", "PINT4", "QUIKOFF"];
    for span in &spans {
        labels.extend([span.from.as_str(), span.to.as_str()]);
        labels.extend(span.parts.iter().copied());
        labels.extend(span.after.as_deref());
    }
    labels.sort_unstable();
    labels.dedup();
    // The program's quiet() waits make it long in AGC time: past the default 10 s, the run
    // stops short of its last spans. DOWNRUPT is held back: quiet() can't keep it out of a span.
    let script = labels
        .iter()
        .fold(Script::to_exit().max_seconds(30.0).without_downrupt(), |script, label| {
            script.point(*label)
        });
    let observation: Observation = oracle
        .run(&rope, &script)
        .unwrap_or_else(|e| panic!("{e:#}\n(files kept in {})", dir.keep().display()));
    assert!(
        observation.exit.is_some(),
        "{size:?}: didn't reach EXIT in {} cycles\n(files kept in {})",
        observation.cycles,
        dir.keep().display()
    );
    assert!(
        observation.restarts.is_empty(),
        "{size:?}: {:?}\n(files kept in {})",
        observation.restarts,
        dir.keep().display()
    );
    spans
        .iter()
        .flat_map(|span| {
            span.measure(&observation.hits)
                .unwrap_or_else(|| panic!("{size:?}: {span:?} never ran\n(files kept in {})", dir.keep().display()))
        })
        .collect()
}

/// How a probe's declared cost follows from what it measured.
#[derive(Debug, Clone, Copy)]
enum Model {
    /// The worst case, the same at every size.
    Fixed,
    /// Each part's worst, the same at every size, but for the parts that walk the timer list: for
    /// each, a line in the timers through its worst at each size.
    Walk { parts: &'static [usize] },
    /// The least line in `TASKNEXT`'s steps through the worst case of 1 step that bounds the worst
    /// of each count after it, or if that would start below 0, the least line from 0 that bounds
    /// them all: a folded step costs more than one that isn't, and the 4th may go on to now.
    Steps,
    /// No model: the declared cost is a bound the test checks only against every case measured.
    /// TASKARM's: its arm, or a catch-up's step of its row then the arm (TASKARMC). The select's:
    /// its mask writes and its steps, in a job's save its own row's (SELECTP), in a
    /// task's two (SELECTT): the task's disarm and arm and the job's stop, each with a walk of the
    /// whole list (docs/proposals/load.md 5.4).
    /// An interrupt's: its run, measured in a loop, can count a round of the loop more or less.
    /// An abort's: what it measured, staged to select nothing, with SELECTP's bound added
    /// (`an_abort_counts_its_select`). BAILOUT's: the worst of FAILREG's fills.
    /// PINJKEY's: pinball's worst way, which the dsky program tests find; here only some of them.
    Bound,
}

fn model(probe: Probe) -> Model {
    match probe {
        Probe::Dispatch | Probe::Idle => Model::Fixed,
        Probe::Call(Symbol::Jobstop | Symbol::Taskdsrm) | Probe::Leave(Symbol::Sleepjob) | Probe::Due(Due::Task) => {
            Model::Walk { parts: &[1] }
        }
        Probe::Call(Symbol::Tasknext) => Model::Steps,
        Probe::Call(
            Symbol::Taskarm | Symbol::Selectp | Symbol::Selectt | Symbol::Pinjkey | Symbol::Pinshow | Symbol::Pinnoshw,
        )
        | Probe::Leave(Symbol::Abtgo | Symbol::Bailout)
        | Probe::Rupt(_)
        | Probe::T4Pass
        | Probe::T4Send
        | Probe::T5Task
        | Probe::T5Step => Model::Bound,
        // DDV's worst path is counted from its code (agc::interp::cost::DDV), not found here.
        Probe::Region(ops) if ops.contains(&"DDV") => Model::Bound,
        // DOT's dearest path is the dearest case's, plus what it could take that none does.
        Probe::Region(ops) if ops.contains(&"DOT") => Model::Bound,
        // VXV's likewise.
        Probe::Region(ops) if ops.contains(&"VXV") => Model::Bound,
        // VAD's and VSU's likewise, through OVERFLOW.
        Probe::Region(ops) if ops.contains(&"VAD") || ops.contains(&"VSU") => Model::Bound,
        // ABVAL's likewise, through SQRT's loops.
        Probe::Region(ops) if ops.contains(&"ABVAL") => Model::Bound,
        // UNIT's likewise, through SQRT's loops and three divisions.
        Probe::Region(ops) if ops.contains(&"UNIT") => Model::Bound,
        // MXV's and VXM's likewise, through three DOTs.
        Probe::Region(ops) if ops.contains(&"MXV") || ops.contains(&"VXM") => Model::Bound,
        _ => Model::Fixed,
    }
}

fn count(size: Size, q: Quantity) -> u64 {
    let n = match q {
        Quantity::Jobs => size.jobs,
        Quantity::Tasks => size.tasks,
        Quantity::Timers => size.timers(),
        Quantity::Steps => panic!("steps are a case's, not a size's"),
        Quantity::Interpreting => usize::from(size.interpreting),
    };
    n as u64
}

/// The one line `base + per × x` through every point, which must have two values of x at least:
/// `(base, per)`.
fn line(q: Quantity, points: &[(u64, u64)], what: &str) -> (i64, i64) {
    let (x0, y0) = points[0];
    let &(x1, y1) = points
        .iter()
        .find(|p| p.0 != x0)
        .unwrap_or_else(|| panic!("{what}: one {q:?} count"));
    let (x0, y0, x1, y1) = (x0 as i64, y0 as i64, x1 as i64, y1 as i64);
    assert_eq!(
        (y1 - y0) % (x1 - x0),
        0,
        "{what}: {points:?} rise by a fraction of an mct a {q:?}"
    );
    let per = (y1 - y0) / (x1 - x0);
    let base = y0 - per * x0;
    for &(x, y) in points {
        assert_eq!(
            base + per * x as i64,
            y as i64,
            "{what}: {points:?} aren't on a line in {q:?}"
        );
    }
    (base, per)
}

/// A walk's cost from each variant's worst at each size, a line in the timers: a node the dearest
/// any variant passes, and the least base that then bounds every point. A variant's nodes cost the
/// same when its points are on a line in the timers; else they are on a plane in the jobs and the
/// tasks, as when a wake passes other jobs' wakes due at the same time, through the armed-word
/// compare, and tasks' due before it, without.
fn walked(each: &[Vec<(Size, u64)>], what: &str) -> (i64, Vec<(Quantity, i64)>) {
    let per = each
        .iter()
        .map(|points| walk_fit(points, what))
        .map(|(_, per_job, per_task)| per_job.max(per_task))
        .max()
        .unwrap();
    let base = each
        .iter()
        .flatten()
        .map(|&(size, y)| y as i64 - per * size.timers() as i64)
        .max()
        .unwrap();
    (base, vec![(Quantity::Timers, per)])
}

/// One variant's walk: `(base, per job, per task)`.
fn walk_fit(points: &[(Size, u64)], what: &str) -> (i64, i64, i64) {
    let at = |q: Quantity| -> Vec<(u64, u64)> { points.iter().map(|&(size, y)| (count(size, q), y)).collect() };
    let timers = at(Quantity::Timers);
    if let Some((base, per)) = fit(&timers) {
        return (base, per, per);
    }
    let (j, t) = (at(Quantity::Jobs), at(Quantity::Tasks));
    let p = |i: usize| (j[i].0 as i64, t[i].0 as i64, j[i].1 as i64);
    let n = points.len();
    let solved = (0..n)
        .flat_map(|a| (a + 1..n).flat_map(move |b| (b + 1..n).map(move |c| (a, b, c))))
        .find_map(|(a, b, c)| {
            let ((x0, y0, z0), (x1, y1, z1), (x2, y2, z2)) = (p(a), p(b), p(c));
            let det = (x1 - x0) * (y2 - y0) - (x2 - x0) * (y1 - y0);
            if det == 0 {
                return None;
            }
            let per_job = ((z1 - z0) * (y2 - y0) - (z2 - z0) * (y1 - y0)) / det;
            let per_task = ((x1 - x0) * (z2 - z0) - (x2 - x0) * (z1 - z0)) / det;
            Some((z0 - per_job * x0 - per_task * y0, per_job, per_task))
        });
    let (base, per_job, per_task) = solved.unwrap_or_else(|| panic!("{what}: {points:?} have no plane"));
    for i in 0..n {
        let (x, y, z) = p(i);
        assert_eq!(
            base + per_job * x + per_task * y,
            z,
            "{what}: {timers:?} aren't on a line in Timers, nor on a plane in Jobs and Tasks"
        );
    }
    (base, per_job, per_task)
}

/// The line through every point, if there is one in whole mcts.
fn fit(points: &[(u64, u64)]) -> Option<(i64, i64)> {
    let (x0, y0) = points[0];
    let &(x1, y1) = points.iter().find(|p| p.0 != x0)?;
    let (x0, y0, x1, y1) = (x0 as i64, y0 as i64, x1 as i64, y1 as i64);
    if (y1 - y0) % (x1 - x0) != 0 {
        return None;
    }
    let per = (y1 - y0) / (x1 - x0);
    let base = y0 - per * x0;
    points
        .iter()
        .all(|&(x, y)| base + per * x as i64 == y as i64)
        .then_some((base, per))
}

/// `base + per × q`, as the interface writes it.
fn grows(base: i64, q: Quantity, per: i64, what: &str) -> Cost {
    let mct = |n: i64| {
        Mct::new(
            n.try_into()
                .unwrap_or_else(|_| panic!("{what}: {base} + {per} × {q:?} has a term below 0")),
        )
    };
    Cost {
        base: mct(base),
        terms: vec![(q, mct(per))],
        square: None,
    }
}

/// The cost `model` gives a probe from every size's cases of it, or `None` for a bound: the
/// model's in the programs where no job interprets, and a term in `interpreting` for what an
/// interpreting MAIN adds, the same at every size. A probe only an interpreting job has (a region)
/// is the model's in those programs.
fn derive(probe: Probe, all: &BTreeMap<Size, Vec<Measured>>) -> Option<Cost> {
    let what = format!("{probe:?}");
    let of = |interpreting: bool| -> BTreeMap<Size, Vec<Measured>> {
        all.iter()
            .filter(|(size, _)| size.interpreting == interpreting)
            .map(|(size, m)| (*size, m.clone()))
            .collect()
    };
    let (basic, interpreting) = (of(false), of(true));
    if !basic.values().flatten().any(|m| m.probe == probe) {
        return derive_in(probe, &interpreting);
    }
    let (Some(mut cost), Some(dearer)) = (derive_in(probe, &basic), derive_in(probe, &interpreting)) else {
        return None;
    };
    assert_eq!(
        (&cost.terms, cost.square),
        (&dearer.terms, dearer.square),
        "{what}: an interpreting job changes more than the base: {cost:?}, {dearer:?}"
    );
    let more = dearer
        .base
        .get()
        .checked_sub(cost.base.get())
        .unwrap_or_else(|| panic!("{what}: cheaper when a job interprets: {cost:?}, {dearer:?}"));
    if more > 0 {
        cost.terms.push((Quantity::Interpreting, Mct::new(more)));
    }
    Some(cost)
}

/// The cost `model` gives a probe from these sizes' cases of it, or `None` for a bound.
fn derive_in(probe: Probe, all: &BTreeMap<Size, Vec<Measured>>) -> Option<Cost> {
    let what = format!("{probe:?}");
    let cases = |size: &Size| all[size].iter().filter(move |m| m.probe == probe);
    let worst = |size: &Size| {
        cases(size)
            .map(Measured::total)
            .max()
            .unwrap_or_else(|| panic!("{what} at {size:?}: no case"))
    };
    // Each part's worst at each size.
    let parts = |size: &Size| {
        cases(size).fold(Vec::new(), |worst: Vec<u64>, m| {
            assert!(
                worst.is_empty() || worst.len() == m.parts.len(),
                "{what}: cases split differently"
            );
            m.parts
                .iter()
                .enumerate()
                .map(|(i, &p)| p.max(worst.get(i).copied().unwrap_or(0)))
                .collect()
        })
    };
    let same = |values: Vec<u64>, of: &str| {
        assert!(
            values.windows(2).all(|w| w[0] == w[1]),
            "{what}: {of} differs with the size: {values:?}"
        );
        values[0]
    };
    match model(probe) {
        Model::Fixed => Some(Cost::fixed(Mct::new(same(all.keys().map(worst).collect(), "the worst")))),
        Model::Walk { parts: walks } => {
            let per_size: Vec<Vec<u64>> = all.keys().map(parts).collect();
            let fixed: u64 = (0..per_size[0].len())
                .filter(|i| !walks.contains(i))
                .map(|i| same(per_size.iter().map(|p| p[i]).collect(), &format!("part {i}")))
                .sum();
            let mut base = fixed as i64;
            let mut terms: Vec<(Quantity, i64)> = Vec::new();
            let mut variants: Vec<&str> = all
                .values()
                .flatten()
                .filter(|m| m.probe == probe)
                .map(|m| m.variant)
                .collect();
            variants.sort_unstable();
            variants.dedup();
            for &walk in walks {
                let each: Vec<Vec<(Size, u64)>> = variants
                    .iter()
                    .map(|&variant| {
                        all.keys()
                            .map(|size| {
                                let worst = cases(size).filter(|m| m.variant == variant).map(|m| m.parts[walk]).max();
                                (
                                    *size,
                                    worst.unwrap_or_else(|| panic!("{what} {variant:?} at {size:?}: no case")),
                                )
                            })
                            .collect()
                    })
                    .collect();
                let (b, of) = walked(&each, &format!("{what} part {walk}"));
                base += b;
                for (q, per) in of {
                    match terms.iter_mut().find(|(t, _)| *t == q) {
                        Some((_, sum)) => *sum += per,
                        None => terms.push((q, per)),
                    }
                }
            }
            let mct = |n: i64| Mct::new(n.try_into().unwrap_or_else(|_| panic!("{what}: a term below 0")));
            Some(Cost {
                base: mct(base),
                terms: terms.into_iter().map(|(q, per)| (q, mct(per))).collect(),
                square: None,
            })
        }
        Model::Steps => {
            let at = |n: u64| {
                all.keys()
                    .flat_map(|size| cases(size).filter(|m| steps(m.variant) == n).map(Measured::total))
                    .max()
                    .unwrap_or_else(|| panic!("{what}: no case of {n} steps"))
            };
            let rise = (2..=STEPS)
                .map(|n| at(n).saturating_sub(at(1)).div_ceil(n - 1))
                .max()
                .unwrap();
            let (base, per) = if at(1) >= rise {
                (at(1) - rise, rise)
            } else {
                (0, (1..=STEPS).map(|n| at(n).div_ceil(n)).max().unwrap())
            };
            Some(grows(base as i64, Quantity::Steps, per as i64, &what))
        }
        Model::Bound => None,
    }
}

/// The steps a `TASKNEXT` case takes: the number its variant starts with.
fn steps(variant: &str) -> u64 {
    let n = variant.split(' ').next().and_then(|n| n.parse().ok());
    n.unwrap_or_else(|| panic!("`{variant}` doesn't start with its steps"))
}

/// What the interface declares a probe costs.
fn declared(probe: Probe) -> Cost {
    let interface = interface();
    if probe == Probe::Dispatch {
        return interface.dispatch().clone();
    }
    match probe {
        Probe::Idle => return interface.idle().clone(),
        Probe::Rupt(rupt) => return interface.handler(rupt).cost.clone(),
        Probe::T5Task => return interface.t5_task().clone(),
        Probe::T5Step => {
            let task = interface.t5_task();
            return Cost {
                base: Mct::new(task.base.get() + interface.t5_step().get()),
                ..task.clone()
            };
        }
        Probe::T4Pass => return Cost::fixed(interface.handler(Rupt::T4).tick.expect("T4RUPT has a `pass`").pass),
        Probe::T4Send => return Cost::fixed(interface.handler(Rupt::T4).tick.expect("T4RUPT has a `send`").send),
        Probe::Due(due) => {
            let per_due = interface.per_due();
            let cost = match due {
                Due::Wake => &per_due.wake,
                Due::Disarmed => &per_due.disarmed,
                Due::Task => &per_due.task,
            };
            return cost.clone();
        }
        _ => {}
    }
    if let Probe::Region(ops) = probe {
        let ops: u64 = ops
            .iter()
            .map(|&op| match op {
                "DLOAD" => agc::interp::cost::DLOAD,
                "DMP" => agc::interp::cost::DMP,
                "DDV" => agc::interp::cost::DDV,
                "STORE" => agc::interp::cost::STORE,
                "VLOAD" => agc::interp::cost::VLOAD,
                "DOT" => agc::interp::cost::DOT,
                "VXV" => agc::interp::cost::VXV,
                "VSTORE" => agc::interp::cost::VSTORE,
                "VAD" => agc::interp::cost::VAD,
                "VSU" => agc::interp::cost::VSU,
                "VXSC" => agc::interp::cost::VXSC,
                "ABVAL" => agc::interp::cost::ABVAL,
                "UNIT" => agc::interp::cost::UNIT,
                "MXV" => agc::interp::cost::MXV,
                "VXM" => agc::interp::cost::VXM,
                "RTB" => agc::interp::cost::VAGREE,
                _ => unreachable!("{op}"),
            })
            .sum();
        let empty = declared(Probe::Call(Symbol::Intpret));
        return Cost::fixed(Mct::new(empty.base.get() + ops));
    }
    let (Probe::Call(symbol) | Probe::Leave(symbol) | Probe::Entry(symbol)) = probe else {
        unreachable!()
    };
    let call = interface.call(symbol).unwrap_or_else(|| panic!("{symbol} has no entry"));
    match (&call.behaviour, probe) {
        (Behaviour::ReturnsOrLeaves { leave, .. }, Probe::Leave(_)) => leave.clone(),
        (b, _) if let Some(cost) = b.cost() => cost.clone(),
        _ => panic!("{probe:?} is measured, but interface.moon declares no cost for it"),
    }
}

/// Every probe measured, in the order they first ran.
fn probes(all: &BTreeMap<Size, Vec<Measured>>) -> Vec<Probe> {
    let mut probes: Vec<Probe> = Vec::new();
    for m in all.values().flatten() {
        if !probes.contains(&m.probe) {
            probes.push(m.probe);
        }
    }
    probes
}

/// Where the costs `declared` gives disagree with what was measured, a line each: a cost that
/// isn't its model's, and a case that costs more than its probe's.
fn disagreements(all: &BTreeMap<Size, Vec<Measured>>, declared: impl Fn(Probe) -> Cost) -> String {
    let mut wrong = String::new();
    for probe in probes(all).into_iter().filter(|&probe| probe != Probe::Scan) {
        let declared = declared(probe);
        if let Some(derived) = derive(probe, all)
            && derived != declared
        {
            writeln!(wrong, "{probe:?}: measured {derived:?}, declared {declared:?}").unwrap();
        }
        for (size, measured) in all {
            for m in measured.iter().filter(|m| m.probe == probe) {
                let at = |q| {
                    if q == Quantity::Steps {
                        steps(m.variant)
                    } else {
                        count(*size, q)
                    }
                };
                let bound = declared.at(at).get();
                if m.total() > bound {
                    writeln!(
                        wrong,
                        "{probe:?} {:?} at {size:?}: {} mct, declared {bound}",
                        m.variant,
                        m.total()
                    )
                    .unwrap();
                }
            }
        }
    }
    wrong
}

/// The measurements, made once for every test here.
fn measured() -> Option<&'static BTreeMap<Size, Vec<Measured>>> {
    static MEASURED: OnceLock<Option<BTreeMap<Size, Vec<Measured>>>> = OnceLock::new();
    MEASURED.get_or_init(measure).as_ref()
}

/// Every cost runtime/interface.moon declares is the worst yaAGC measures, or for the select a bound
/// on it, and every one is measured; no case at any size costs more than it declares.
#[test]
fn the_runtime_costs_what_the_interface_declares() {
    let Some(all) = measured() else { return };
    let wrong = disagreements(all, declared);
    assert!(wrong.is_empty(), "runtime/interface.moon's costs are wrong:\n{wrong}");
    let probes = probes(all);
    assert!(probes.contains(&Probe::Dispatch));
    assert!(probes.contains(&Probe::Idle));
    // DOWNRUPT is measured in tests/runtime.rs, whose downlist test runs it with the runtime.
    for rupt in Rupt::ALL.into_iter().filter(|&rupt| rupt != Rupt::Down) {
        assert!(probes.contains(&Probe::Rupt(rupt)), "{} isn't measured", rupt.name());
    }
    assert!(probes.contains(&Probe::T5Task), "T5RUPT's task isn't measured");
    assert!(probes.contains(&Probe::T5Step), "T5RUPT's step isn't measured");
    assert!(probes.contains(&Probe::T4Pass), "T4RUPT's pass isn't measured");
    assert!(probes.contains(&Probe::T4Send), "T4RUPT's send isn't measured");
    for due in [Due::Wake, Due::Disarmed, Due::Task] {
        assert!(probes.contains(&Probe::Due(due)), "per_due.{due:?} isn't measured");
    }
    for call in interface().calls() {
        let measured = |probe| probes.contains(&probe);
        let symbol = call.symbol;
        let ok = match &call.behaviour {
            Behaviour::Leaves(None) => true,
            Behaviour::ReturnsOrLeaves { .. } => measured(Probe::Call(symbol)) && measured(Probe::Leave(symbol)),
            Behaviour::Yields(_) | Behaviour::Sleeps(_) | Behaviour::Leaves(Some(_)) => measured(Probe::Leave(symbol)),
            Behaviour::ContinuesToEntry(_) => measured(Probe::Entry(symbol)),
            Behaviour::Returns(_) | Behaviour::DependsOnError(_) => measured(Probe::Call(symbol)),
        };
        assert!(ok, "{symbol} declares a cost, and nothing here measures it");
    }
}

/// `CHANJOB`'s walk costs no more than the WCET analysis charges it besides the steps: a step's
/// scan, its way to the row's `SELDO` and back round to `CHJREL`, at most `SELSTEP_SCAN` when the
/// row is the last of its word, and an empty word at most `SELSTEP_WORD`, which the scan that finds
/// none left bounds, as it tests one word with all the rest of a scan. No size has 14 rows, so the
/// scan to the word's last row is the line through each size's last row, at row 13.
#[test]
fn a_select_walk_costs_what_the_analysis_charges() {
    let Some(all) = measured() else { return };
    let scans = |size: &Size| {
        let cases: Vec<&Measured> = all[size].iter().filter(|m| m.probe == Probe::Scan).collect();
        let [to, round] = cases[..] else {
            panic!("{size:?}: {cases:?}")
        };
        (to.total(), round.parts[0], round.parts[1])
    };
    let points: Vec<(u64, u64)> = all
        .keys()
        .map(|size| ((size.jobs + size.tasks - 1) as u64, scans(size).0))
        .collect();
    let (base, per) = line(Quantity::Jobs, &points, "the scan to the last row");
    let to_last = base + 13 * per;
    for size in all.keys() {
        let (_, round, none) = scans(size);
        eprintln!(
            "{size:?}: scan to row 13 {to_last} + round {round} (SELSTEP_SCAN {SELSTEP_SCAN}); none left {none} (SELSTEP_WORD {SELSTEP_WORD})"
        );
        assert!(
            to_last as u64 + round <= SELSTEP_SCAN,
            "{size:?}: a step's scan, {to_last} + {round} mct, over SELSTEP_SCAN {SELSTEP_SCAN}"
        );
        assert!(
            none <= SELSTEP_WORD,
            "{size:?}: the scan that finds none, {none} mct, over SELSTEP_WORD {SELSTEP_WORD}"
        );
    }
}

/// An abort's declared cost holds its select too: the worst abort measured, staged to select
/// nothing, and SELECTP's declared cost on top, at every size.
#[test]
fn an_abort_counts_its_select() {
    let Some(all) = measured() else { return };
    let abort = declared(Probe::Leave(Symbol::Abtgo));
    let select = declared(Probe::Call(Symbol::Selectp));
    for (size, measured) in all {
        let at = |q| count(*size, q);
        let worst = measured
            .iter()
            .filter(|m| m.probe == Probe::Leave(Symbol::Abtgo))
            .map(Measured::total)
            .max()
            .unwrap_or_else(|| panic!("{size:?}: no abort measured"));
        let (abort, select) = (abort.at(at).get(), select.at(at).get());
        assert!(
            worst + select <= abort,
            "{size:?}: an abort, {worst} mct, and its select, {select}, over the {abort} declared"
        );
    }
}

/// An undercount fails, of each kind of model: a cost an mct under its worst case, or one that
/// grows an mct slower than it. SELECTP's bound, too, fails when it's under a case measured.
#[test]
fn an_undercount_fails() {
    let Some(all) = measured() else { return };
    // Less `base`, less `per` on each term, and without its square unless `square`.
    let under = |base: u64, per: u64, square: bool| {
        move |cost: Cost| Cost {
            base: Mct::new(cost.base.get() - base),
            terms: cost.terms.iter().map(|&(q, m)| (q, Mct::new(m.get() - per))).collect(),
            square: cost.square.filter(|_| square),
        }
    };
    let cases = [
        (Probe::Call(Symbol::Clocknow), under(1, 0, true), "Call(Clocknow): measured"),
        (Probe::Call(Symbol::Jobstop), under(1, 0, true), "Call(Jobstop): measured"),
        (
            Probe::Call(Symbol::Taskarm),
            // Less the 10 mct its base holds for the clock's phase, which the worst case may not use.
            under(10, 1, true),
            "Call(Taskarm) \"a pending step\" at",
        ),
        (Probe::Call(Symbol::Tasknext), under(0, 1, true), "Call(Tasknext): measured"),
        (
            Probe::Leave(Symbol::Sleepjob),
            under(0, 1, true),
            "Leave(Sleepjob) \"E list, wrapped\" at",
        ),
        (Probe::Dispatch, under(1, 0, true), "Dispatch \"started, all ready\" at"),
        (Probe::Rupt(Rupt::T3), under(1, 0, true), "Rupt(T3) \"not due, wrapped\" at"),
        (Probe::Due(Due::Task), under(0, 1, true), "Due(Task): measured"),
        (Probe::Idle, under(1, 0, true), "Idle: measured"),
        // T5RUPT's armed run, and its step: `task` and `step` are each the worst measured.
        (Probe::T5Task, under(1, 0, true), "T5Task \"armed\" at"),
        (Probe::T5Step, under(1, 0, true), "T5Step \"armed, its step pending\" at"),
    ];
    let cases = cases
        .into_iter()
        .map(|(probe, under, message)| (probe, Box::new(under) as Box<dyn Fn(Cost) -> Cost>, message))
        .chain([(
            Probe::Call(Symbol::Selectp),
            // A bound of 300 mct is under the measured worst, a job's stop with every wake on.
            Box::new(|_| Cost::fixed(Mct::new(300))) as Box<dyn Fn(Cost) -> Cost>,
            "Call(Selectp) \"P01, wakes on\" at",
        )]);
    for (undercounted, under, message) in cases {
        let wrong = disagreements(all, |probe| {
            let cost = declared(probe);
            if probe == undercounted { under(cost) } else { cost }
        });
        assert!(wrong.contains(message), "{undercounted:?}, undercounted, gave:\n{wrong}");
        assert!(
            wrong.lines().all(|line| line.starts_with(&format!("{undercounted:?}"))),
            "{wrong}"
        );
    }
}

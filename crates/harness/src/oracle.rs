//! The oracle: runs an assembled program and reports what happened, as plain data.
//!
//! [`YaAgc`] is the only [`Oracle`] today. It drives yaAGC's debugger with the patches in
//! `scripts/yaagc-patches/`: `info cycles`, `until-cycle`, `--fast`, `gojam`, `inject`,
//! `at-cycle`, `--io-log`, `reset`, marks and checkpoints.

use std::{
    path::{Path, PathBuf},
    sync::{Arc, Mutex},
    time::Duration,
};

use agc::{
    Word,
    runtime::{EXIT, GOJAM, TEST_END_WORDS, TestEnd},
};
use anyhow::{Context, bail};

use crate::{
    Rope, Toolchain,
    debugger::{Debugger, PROMPT},
    dsky::{self, Display, Key},
    world::{self, Frame, Lm, Radar, World},
};

/// The AGC's memory cycle time (MCT) is 12 cycles of its 1.024 MHz clock.
pub const CYCLES_PER_SECOND: f64 = 1_024_000.0 / 12.0;

/// AGC time, in MCTs, for `seconds` of simulated time.
#[must_use]
pub fn cycles(seconds: f64) -> u64 {
    (seconds * CYCLES_PER_SECOND).round() as u64
}

/// Runs a program and observes it.
pub trait Oracle {
    fn run(&self, rope: &Rope, script: &Script) -> anyhow::Result<Observation>;
}

/// What a run should do: where it ends, what it watches and what it does along the way.
#[derive(Debug, Clone)]
#[must_use]
pub struct Script {
    /// The run ends when the program reaches this label. With `None`, it runs for `max_cycles`.
    pub stop: Option<String>,
    /// The run also ends, without reaching `stop`, after this many MCTs.
    pub max_cycles: u64,
    /// Labels whose every arrival is recorded with its cycle, in [`Observation::hits`].
    pub points: Vec<String>,
    /// Erasables read when the run ends.
    pub symbols: Vec<String>,
    /// Erasables read when the run ends if the rope has them ([`Rope::defines`]): the test
    /// words, which a program has only if its code names them.
    pub if_defined: Vec<String>,
    /// Restarts and inputs, each at a point or a cycle.
    pub events: Vec<Event>,
    /// Whether to record every instruction the run executes, in [`Observation::trace`]: for a
    /// sweep's undisturbed run.
    pub trace: bool,
    /// Marks to log as the run arrives at them, in [`Observation::marks`]: for the timing checks
    /// (docs/proposals/timing.md 5.3).
    pub marks: Option<Marks>,
    /// The LM a world outside the rope flies, coupled to the AGC a frame at a time as NASSP's
    /// is ([`crate::world`]), with the THRUST and ALTM drain on; its frames are in
    /// [`Observation::world`]. Without one the counters aren't drained.
    pub world: Option<Lm>,
    /// What the landing radar answers the whole run (patch 0028's `radar`), for a test with no
    /// world; a world answers from its model, each frame.
    pub radar: Option<Radar>,
    /// Whether DOWNRUPT comes, every 20 ms as NASSP's telemetry raises it (patch 0034): off
    /// ([`Self::without_downrupt`]) only for the cost measurements, whose spans must have no
    /// interrupt in them.
    pub downrupt: bool,
    /// Words to poke into erasable before the run starts, each its flat address and value: a
    /// pad load (docs/proposals/pad-load.md 4). Each run starts from power-on erasable, a fresh
    /// yaAGC's or a `reset` one's, so each loads them again.
    pub pad: Vec<(u16, u16)>,
    /// The run this one adds events to, which it may start partway through ([`Self::rewinding`]).
    pub rewind: Option<Rewind>,
}

/// A run that [`Script::rewinding`] made: `base`, the run as it was then, whose run took a
/// checkpoint every `every` cycles.
#[derive(Debug, Clone)]
pub struct Rewind {
    base: Arc<Script>,
    every: u64,
}

impl Script {
    /// Runs to `EXIT`, for at most 10 s of AGC time.
    pub fn to_exit() -> Self {
        Self {
            stop: Some(EXIT.to_string()),
            ..Self::for_seconds(10.0)
        }
    }

    /// Runs for `seconds` of AGC time, without stopping at a label.
    pub fn for_seconds(seconds: f64) -> Self {
        Self {
            stop: None,
            max_cycles: cycles(seconds),
            points: Vec::new(),
            symbols: Vec::new(),
            if_defined: Vec::new(),
            events: Vec::new(),
            trace: false,
            marks: None,
            world: None,
            radar: None,
            downrupt: true,
            pad: Vec::new(),
            rewind: None,
        }
    }

    /// Lets the runs of this script with events added ([`Self::at`]) start partway through,
    /// where those events don't change it yet: at the last checkpoint before the first added
    /// event of those yaAGC took every `every` cycles in a run of this script. The run is the
    /// one from power-on to the cycle and the I/O log word for word: what it logged before the
    /// checkpoint is that run's. Only a script with its events all at cycles, no world and no
    /// trace rewinds, and only runs that add events at cycles and change nothing else.
    pub fn rewinding(mut self, every: u64) -> Self {
        self.rewind = None;
        self.rewind = Some(Rewind {
            base: Arc::new(self.clone()),
            every: every.max(1),
        });
        self
    }

    /// The cycle from which this run differs from its [`Rewind::base`], if it can rewind.
    fn rewinds_before(&self) -> Option<(&Rewind, u64)> {
        let rewind = self.rewind.as_ref()?;
        let base = &*rewind.base;
        let at_cycles = |events: &[Event]| -> Option<Vec<u64>> {
            events
                .iter()
                .map(|event| match event.when {
                    When::Cycle(cycle) => Some(cycle),
                    When::Point { .. } | When::Reached { .. } => None,
                })
                .collect()
        };
        let same = base.world.is_none()
            && !base.trace
            && !self.trace
            && self.world.is_none()
            && self.stop == base.stop
            && self.max_cycles == base.max_cycles
            && self.points == base.points
            && self.marks == base.marks
            && self.pad == base.pad
            && self.radar == base.radar
            && self.downrupt == base.downrupt
            && self.events.starts_with(&base.events);
        if !same {
            return None;
        }
        at_cycles(&base.events)?;
        let added = at_cycles(&self.events[base.events.len()..])?;
        Some((rewind, added.into_iter().min().unwrap_or(u64::MAX)))
    }

    pub fn read(mut self, symbol: impl Into<String>) -> Self {
        self.symbols.push(symbol.into());
        self
    }

    /// Reads `symbol` at the end if the rope defines it.
    pub fn read_if_defined(mut self, symbol: impl Into<String>) -> Self {
        self.if_defined.push(symbol.into());
        self
    }

    pub fn point(mut self, label: impl Into<String>) -> Self {
        self.points.push(label.into());
        self
    }

    pub fn traced(mut self) -> Self {
        self.trace = true;
        self
    }

    pub fn marked(mut self, marks: Marks) -> Self {
        self.marks = Some(marks);
        self
    }

    /// Flies `lm` in the world ([`Self::world`]).
    pub fn with_world(mut self, lm: Lm) -> Self {
        self.world = Some(lm);
        self
    }

    /// Answers every radar reading with `radar` ([`Self::radar`]).
    pub fn with_radar(mut self, radar: Radar) -> Self {
        self.radar = Some(radar);
        self
    }

    /// Runs with DOWNRUPT held back ([`Self::downrupt`]).
    pub fn without_downrupt(mut self) -> Self {
        self.downrupt = false;
        self
    }

    /// Loads the pad, `words` each a flat address and its value, before the run starts.
    pub fn loaded(mut self, words: Vec<(u16, u16)>) -> Self {
        self.pad = words;
        self
    }

    pub fn max_seconds(mut self, seconds: f64) -> Self {
        self.max_cycles = cycles(seconds);
        self
    }

    /// Presses `keys` on the DSKY, from [`dsky::FIRST_KEY`] on, one every `gap` seconds, as
    /// [`dsky::KEY_INTERVAL`]. PRO is held on channel 032 for [`dsky::PRO_HOLD`].
    pub fn keys(self, keys: &[Key], gap: f64) -> Self {
        self.keys_from(dsky::FIRST_KEY, keys, gap)
    }

    /// Presses `keys` as [`Script::keys`] does, the first at `start` seconds.
    pub fn keys_from(self, start: f64, keys: &[Key], gap: f64) -> Self {
        keys.iter().enumerate().fold(self, |script, (i, key)| {
            #[allow(clippy::cast_precision_loss)]
            let at = start + gap * i as f64;
            if *key == Key::Proceed {
                let inject = |value| Action::Inject {
                    channel: dsky::PRO_CHANNEL,
                    value,
                };
                return script
                    .at(When::Cycle(cycles(at)), inject(dsky::PRO_HELD))
                    .at(When::Cycle(cycles(at + dsky::PRO_HOLD)), inject(dsky::PRO_RELEASED));
            }
            script.at(
                When::Cycle(cycles(at)),
                Action::Inject {
                    channel: dsky::KEY_CHANNEL,
                    value: key.code(),
                },
            )
        })
    }

    pub fn at(mut self, when: When, action: Action) -> Self {
        let labels = match &when {
            When::Cycle(_) => &[][..],
            When::Point { label, .. } => std::slice::from_ref(label),
            When::Reached { labels, .. } => &labels[..],
        };
        for label in labels {
            if !self.points.contains(label) {
                self.points.push(label.clone());
            }
        }
        self.events.push(Event { when, action });
        self
    }
}

/// A mark file, `LABEL INDEX` a line, and the erasable word each mark reads (`CURJOB`, say).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Marks {
    /// Beside the rope, so its name is short enough for a debugger command.
    pub file: PathBuf,
    pub word: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Event {
    pub when: When,
    pub action: Action,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum When {
    /// At the first instruction boundary at or after this cycle. At one cycle a GOJAM comes
    /// first, then the rest in the script's order.
    Cycle(u64),
    /// The `hit`th time (counting from 1) the program reaches `label`.
    Point { label: String, hit: usize },
    /// `after` MCTs past the `hit`th time (counting from 1) the program reaches any of `labels`,
    /// counted together: one named point of a program can be several labels. A restart test's
    /// `restart-at:` (semantics 16.6) is one of these.
    Reached { labels: Vec<String>, hit: usize, after: u64 },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Action {
    /// A forced restart, exact to the instruction.
    Gojam,
    /// Write an input channel and raise its interrupt (KEYRUPT1 for 015).
    Inject { channel: u16, value: u16 },
}

/// Input channel `channel` (31 or 32) as the script's inputs at cycles have left it by `cycle`,
/// for the world's isolation valves and its crew: yaAGC starts both at 077777, nothing pressed,
/// closed or out of detent.
fn scripted_channel(events: &[Event], channel: u16, cycle: u64) -> u16 {
    events
        .iter()
        .filter_map(|event| match (&event.when, event.action) {
            (When::Cycle(at), Action::Inject { channel: c, value }) if c == channel && *at <= cycle => Some((*at, value)),
            _ => None,
        })
        .max_by_key(|(at, _)| *at)
        .map_or(0o77777, |(_, value)| value)
}

/// Everything a run showed, for the tests to compare with what they expect.
#[derive(Debug, Clone, Default)]
pub struct Observation {
    /// The cycle at which the program reached the script's `stop` label, if it did.
    pub exit: Option<u64>,
    /// The cycle at which the run ended.
    pub cycles: u64,
    /// The script's `symbols`, as read at the end.
    pub symbols: Vec<(String, Word)>,
    /// Every arrival at one of the script's points, in order.
    pub hits: Vec<Hit>,
    /// Every restart after power-up, in order.
    pub restarts: Vec<Restart>,
    /// Every write to an output channel, in order.
    pub io: Vec<IoWrite>,
    /// With [`Script::trace`], every instruction the run began, in order.
    pub trace: Vec<Step>,
    /// With [`Script::marks`], every arrival at a mark, in order.
    pub marks: Vec<Mark>,
    /// With [`Script::world`], the world's every frame, in order.
    pub world: Vec<Frame>,
    /// The debugger conversation, for failure messages.
    pub transcript: String,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Hit {
    pub label: String,
    pub cycle: u64,
    /// The MCTs of `cycle` the timers' increments took (TIME1 to TIME6).
    pub timers: u64,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Restart {
    pub cycle: u64,
    /// Channel 077's alarm bits, for a hardware alarm. `None` for a forced restart.
    pub alarm: Option<u16>,
}

/// An instruction about to run: the cycle, where a GOJAM [`When::Cycle`] at it would come, and
/// its address.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Step {
    pub cycle: u64,
    pub place: Place,
}

/// Where an instruction is: Z, and the bank Z is in when it's switchable (0 when it isn't).
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Place {
    pub bank: u16,
    pub z: u16,
}

impl Place {
    /// From Z, BB and channel 7, as yaAGC's `trace` writes them: switched erasable is banked by
    /// EB, switched fixed by FB and, for banks 30 to 37, the superbank bits. `bank` tells places
    /// apart; it isn't always the bank's number.
    fn new(z: u16, bb: u16, channel7: u16) -> Self {
        let bank = match z {
            0o1400..0o2000 => bb & 0o7,
            0o2000..0o4000 => match bb >> 10 {
                // The superbank bits pick which banks 30 to 37 are; keep them apart from the rest.
                fb @ 0o30.. => fb | (channel7 & 0o160) << 1,
                fb => fb,
            },
            _ => 0,
        };
        Self { bank, z }
    }
}

/// An arrival at a mark, as patch 0019 logs it: the times are MCTs since power-up.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Mark {
    /// The mark's index in the mark file.
    pub index: u32,
    /// As a breakpoint at the mark would report it.
    pub cycle: u64,
    /// The MCTs counter increments took: the timers, the CDUs, every unprogrammed sequence.
    pub stolen: u64,
    /// The MCTs interrupts took, each from the decision to take it to the end of its RESUME,
    /// less those stolen meanwhile. An interrupt's own marks see it grow only at its RESUME.
    pub isr: u64,
    /// The interrupt the mark is in (KEYRUPT1 is 5), or `None` outside one.
    pub rupt: Option<u8>,
    /// Whether interrupts were allowed: false from an INHINT to its RELINT. Taking an interrupt
    /// leaves it as it was: `rupt` says the mark is in one.
    pub interrupts_allowed: bool,
    /// The script's mark word, or 0 without one.
    pub word: u16,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct IoWrite {
    pub cycle: u64,
    pub channel: u16,
    pub value: u16,
}

impl Observation {
    #[must_use]
    pub fn value(&self, symbol: &str) -> Option<Word> {
        self.symbols.iter().find(|(name, _)| name == symbol).map(|(_, word)| *word)
    }

    /// How the program ended through a test state, from the [`TEST_END_WORDS`] the script read:
    /// `None` if it didn't, or if the program has no test state and so no such words.
    pub fn test_end(&self) -> Result<Option<TestEnd>, String> {
        match TEST_END_WORDS.map(|symbol| self.value(symbol)) {
            [Some(end), Some(code)] => TestEnd::from_words([end.bits(), code.bits()]),
            [None, None] => Ok(None),
            _ => Err(format!("only one of {TEST_END_WORDS:?} was read")),
        }
    }

    /// Why a run that didn't reach `EXIT` may not have, when its words say: a test that ended in
    /// `goto $tests::pass` but went on running. That ends only its own job, and the scheduler goes
    /// to `EXIT` once every job has ended and nothing is left on the timer list.
    #[must_use]
    pub fn why_no_exit(&self) -> Option<&'static str> {
        (self.exit.is_none() && self.test_end() == Ok(Some(TestEnd::Pass))).then_some(
            "it went to `$tests::pass`, which ends only its own job: the program reaches EXIT \
             once every job has ended and no task is armed. Disarm the tasks (`$core::disarm(T)`) \
             and stop the other jobs (`$core::stop(J)`) before `goto $tests::pass`",
        )
    }

    /// MCTs from the first arrival at `from` to the first arrival at `to` after it. The run's
    /// end counts as an arrival at the script's `stop` label.
    #[must_use]
    pub fn cycles_between(&self, from: &str, to: &str) -> Option<u64> {
        let start = self.hits.iter().position(|hit| hit.label == from)?;
        let end = self.hits[start + 1..].iter().find(|hit| hit.label == to)?;
        Some(end.cycle - self.hits[start].cycle)
    }

    /// As [`Self::cycles_between`], less the MCTs the timers' increments took between them: what
    /// the code itself cost, wherever the 10 ms ticks fell.
    #[must_use]
    pub fn code_cycles_between(&self, from: &str, to: &str) -> Option<u64> {
        let start = self.hits.iter().position(|hit| hit.label == from)?;
        let end = self.hits[start + 1..].iter().find(|hit| hit.label == to)?;
        let start = &self.hits[start];
        Some((end.cycle - start.cycle) - (end.timers - start.timers))
    }

    /// What the DSKY shows at the end of the run.
    #[must_use]
    pub fn display(&self) -> Display {
        Display::from_writes(&self.io)
    }

    /// The writes to one channel.
    pub fn writes_to(&self, channel: u16) -> impl Iterator<Item = &IoWrite> {
        self.io.iter().filter(move |write| write.channel == channel)
    }
}

/// yaAGC with our patches, driven through its debugger.
#[derive(Debug, Clone)]
pub struct YaAgc {
    pub toolchain: Toolchain,
    /// Guards against a hung yaAGC. Runs are limited in AGC time by `Script::max_cycles`.
    pub wall_limit: Duration,
}

impl YaAgc {
    #[must_use]
    pub fn new(toolchain: Toolchain) -> Self {
        Self {
            toolchain,
            wall_limit: Duration::from_secs(60),
        }
    }
}

impl Oracle for YaAgc {
    fn run(&self, rope: &Rope, script: &Script) -> anyhow::Result<Observation> {
        if let Some(marks) = &script.marks
            && marks.file.parent() != rope.path.parent()
        {
            bail!(
                "the mark file {} isn't beside the rope {}",
                marks.file.display(),
                rope.path.display()
            );
        }
        let rewinds = script.rewinds_before();
        let (mut debugger, mut held) = match rope.idle.take(&self.toolchain.yaagc, rewinds.map(|(r, _)| r)) {
            Some(idle) => idle,
            None => {
                let debugger = Debugger::start(&self.toolchain.yaagc, &rope.path, Some(Path::new("-")), self.wall_limit)?;
                (debugger, None)
            }
        };
        debugger.restart_clock(self.wall_limit);
        let mut reads = script.symbols.clone();
        reads.extend(script.if_defined.iter().filter(|symbol| rope.defines(symbol)).cloned());

        // A run that can rewind starts at the last checkpoint before its first added event, once
        // this yaAGC has run the base and taken them. On an error the debugger is dropped, which
        // stops its yaAGC.
        let mut start = Start::PowerOn;
        if let Some((rewind, first)) = rewinds {
            if !held.as_ref().is_some_and(|held| held.of(rewind)) {
                let (observation, log, taken) = run_once(&mut debugger, &rewind.base, &[], Start::Checkpointing(rewind.every))?;
                let taken = parse_checkpoints(&taken).context("`checkpoints` answered no list")?;
                held = Some(Checkpoints {
                    base: rewind.base.clone(),
                    every: rewind.every,
                    taken,
                    log,
                    observation,
                });
            }
            let held = held.as_ref().expect("just taken");
            if let Some(k) = held.taken.iter().rposition(|&(cycle, _)| cycle < first) {
                start = Start::Rewind {
                    checkpoint: k,
                    added: rewind.base.events.len(),
                };
            }
        }
        let (mut observation, mut log, _) = run_once(&mut debugger, script, &reads, start)?;
        if let (Start::Rewind { checkpoint, .. }, Some(held)) = (start, &held) {
            // A rewound run logged only what came after its checkpoint, and stopped only after
            // it: the rest is the base run's.
            let (at, length) = held.taken[checkpoint];
            log.insert_str(0, &held.log[..length]);
            let before = |cycle: u64| cycle < at;
            let hits = held.observation.hits.iter().filter(|hit| before(hit.cycle)).cloned();
            observation.hits = hits.chain(observation.hits).collect();
            let restarts = held
                .observation
                .restarts
                .iter()
                .filter(|restart| before(restart.cycle))
                .copied();
            observation.restarts = restarts.chain(observation.restarts).collect();
        }
        rope.idle.put(&self.toolchain.yaagc, debugger, held);
        finish(observation, &log)
    }
}

/// Where a run starts.
#[derive(Debug, Clone, Copy)]
enum Start {
    /// At power-on.
    PowerOn,
    /// At power-on, taking a checkpoint every so many cycles.
    Checkpointing(u64),
    /// At a checkpoint of the script's base, with the events from `added` on still to queue.
    Rewind { checkpoint: usize, added: usize },
}

/// One run of `script` from `start`: its observation but what the I/O log shows, the log, and
/// with [`Start::Checkpointing`] the answer to `checkpoints`. The run ends with `reset`, which
/// prints this run's I/O log, kept in memory (`--io-log=-`), and starts the next run's; the yaAGC
/// then waits with the rope for that run: starting a yaAGC costs more than most runs. The log
/// goes in the observation's transcript only as its length.
fn run_once(
    debugger: &mut Debugger,
    script: &Script,
    reads: &[String],
    start: Start,
) -> anyhow::Result<(Observation, String, String)> {
    let mut last = Vec::new();
    if let Start::Checkpointing(_) = start {
        last.push("checkpoints".to_string());
    }
    last.push("reset -".to_string());
    let (mut observation, mut answers) = run_script(debugger, script, reads, start, &last)
        .map_err(|e| anyhow::anyhow!("{e:#}\nTranscript:\n{}", debugger.transcript()))?;
    observation.transcript = debugger.take_transcript();
    let reset = answers.pop().expect("reset answers");
    let Some(log) = io_log(&reset) else {
        bail!(
            "`reset -` printed no log: {} (is .agc-tools stale? rerun scripts/install-agc-tools.sh)",
            reset.trim()
        );
    };
    // The transcript ends with the answer and its prompt.
    let transcript = &mut observation.transcript;
    let at = log.as_ptr() as usize - reset.as_ptr() as usize;
    if let Some(answer) = transcript.len().checked_sub(reset.len() + PROMPT.len())
        && transcript.get(answer + at..answer + at + log.len()) == Some(log)
    {
        transcript.replace_range(answer + at..answer + at + log.len(), "");
    }
    let log = log.to_string();
    Ok((observation, log, answers.pop().unwrap_or_default()))
}

/// The log in `reset -`'s answer, `Log of N bytes.`, the N bytes, then `Reset.`.
fn io_log(reset: &str) -> Option<&str> {
    let (_, rest) = reset.split_once("Log of ")?;
    let (length, rest) = rest.split_once(" bytes.\n")?;
    let log = rest.get(..length.parse().ok()?)?;
    rest[log.len()..].contains("Reset.").then_some(log)
}

/// What `checkpoints` listed: each checkpoint's cycle and the I/O log's length then.
fn parse_checkpoints(answer: &str) -> Option<Vec<(u64, usize)>> {
    let mut taken = Vec::new();
    for line in answer.lines() {
        if let Some(rest) = line.strip_prefix("Checkpoint ") {
            let (_, rest) = rest.split_once(" at cycle ")?;
            let (cycle, length) = rest.split_once(" log ")?;
            taken.push((cycle.parse().ok()?, length.parse().ok()?));
        } else if line.starts_with("Checkpoints: ") {
            return Some(taken);
        }
    }
    None
}

/// `observation` with what its I/O log, `log`, shows.
fn finish(mut observation: Observation, log: &str) -> anyhow::Result<Observation> {
    let Log { io, trace, marks } = parse_io_log(log)?;
    // A hardware alarm logs channel 077 at the cycle of its GOJAM, just before the restart.
    for restart in &mut observation.restarts {
        restart.alarm = io
            .iter()
            .rev()
            .find(|write| write.channel == 0o77 && write.cycle <= restart.cycle)
            .filter(|write| restart.cycle - write.cycle <= 4)
            .map(|write| write.value);
    }
    observation.io = io;
    observation.trace = trace;
    observation.marks = marks;
    Ok(observation)
}

/// The yaAGCs that have run a rope and wait at their prompt, reset, each with its binary: a run
/// takes one of the yaAGC it asks for. Clones share them; dropping the last stops them.
#[derive(Clone, Default)]
pub(crate) struct Idle(Arc<Mutex<Vec<Waiting>>>);

/// A yaAGC at its prompt: its binary, and the checkpoints it holds.
type Waiting = (PathBuf, Debugger, Option<Checkpoints>);

/// The checkpoints a yaAGC took in a run of `base` (`checkpoint-every`), each its cycle and the
/// length of the I/O log then, with that run's log and what it observed.
struct Checkpoints {
    base: Arc<Script>,
    every: u64,
    taken: Vec<(u64, usize)>,
    log: String,
    observation: Observation,
}

impl Checkpoints {
    fn of(&self, rewind: &Rewind) -> bool {
        Arc::ptr_eq(&self.base, &rewind.base) && self.every == rewind.every
    }
}

impl Idle {
    /// A yaAGC of `yaagc`, one holding `rewind`'s checkpoints if one does.
    fn take(&self, yaagc: &Path, rewind: Option<&Rewind>) -> Option<(Debugger, Option<Checkpoints>)> {
        let mut idle = self.0.lock().unwrap();
        let holds = |held: &Option<Checkpoints>| held.as_ref().zip(rewind).is_some_and(|(held, rewind)| held.of(rewind));
        let at = idle
            .iter()
            .rposition(|(binary, _, held)| binary == yaagc && holds(held))
            .or_else(|| idle.iter().rposition(|(binary, ..)| binary == yaagc))?;
        let (_, debugger, held) = idle.swap_remove(at);
        Some((debugger, held))
    }

    fn put(&self, yaagc: &Path, debugger: Debugger, held: Option<Checkpoints>) {
        self.0.lock().unwrap().push((yaagc.to_owned(), debugger, held));
    }
}

impl std::fmt::Debug for Idle {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{} idle yaAGCs", self.0.lock().map_or(0, |idle| idle.len()))
    }
}

/// Runs `script`, then sends `last`, and returns its answer with the observation.
///
/// Commands go in batches, one a stop: what to do at it, the next stop cycle (a world's frame),
/// `cont` and `info cycles`. A round trip to yaAGC costs more than most of the commands in it,
/// so timed events don't stop the run: yaAGC queues them (`at-cycle`) and takes each at its
/// cycle.
fn run_script(
    debugger: &mut Debugger,
    script: &Script,
    symbols: &[String],
    start: Start,
    last: &[String],
) -> anyhow::Result<(Observation, Vec<String>)> {
    let mut observation = Observation::default();
    let mut batch = Batch::default();

    for &(address, value) in &script.pad {
        batch.push(format!("poke {address:o} {value:o}"), "Poked");
    }
    if !script.downrupt {
        batch.push("downrupt off".to_string(), "Downrupt off.");
    }
    if script.trace {
        batch.push("trace".to_string(), "Tracing");
    }
    if let Some(marks) = &script.marks {
        // yaAGC runs beside the rope, and reads at most 128 bytes of a command.
        let name = marks
            .file
            .file_name()
            .and_then(|name| name.to_str())
            .expect("a mark file has a name");
        batch.push(format!("mark-file {name}"), "Marks: ");
        if let Some(word) = &marks.word {
            batch.push(format!("mark-word {word}"), "Mark word ");
        }
        batch.push("marks on".to_string(), "Marks on.");
    }
    // The world ends each frame at the first stop at or after it, where yaAGC answers for the
    // frame (`until-cycle N world`). It takes the answer and steps a frame ahead, and its `world`
    // exchange, with the `cont` after that stop, sends the PIPAs' pulses for the frame to come,
    // each at the cycle it accrues, and the gimbals as they are now.
    let mut world = script.world.as_ref().map(World::new);
    let mut next_frame = world.as_ref().map(|_| world::FRAME);
    let mut stepped: Option<([i32; 3], f64)> = None;
    if let (Some(lm), Some(world)) = (&script.world, &mut world) {
        batch.push("drain on".to_string(), "Drain on.");
        if lm.armed {
            batch.push(format!("inject 30 {:o}", world::ARMED_CHANNEL30), "Injected");
        }
        stepped = Some(step_world(&mut batch, world, 0, world::FRAME));
    }
    // Without a world, the script's radar answers the whole run.
    if world.is_none()
        && let Some(radar) = script.radar
    {
        batch.push(radar.command(), "Radar CH12 ");
    }
    let stop = script.stop.as_deref();
    let mut labels: Vec<&str> = std::iter::once(GOJAM).chain(stop).collect();
    for point in &script.points {
        if !labels.contains(&point.as_str()) {
            labels.push(point);
        }
    }
    for label in &labels {
        batch.push(format!("break {label}"), "Breakpoint ");
    }

    // A `Reached` event with an `after` is queued when its point is reached. A rewound run
    // has the base's queued from its checkpoint.
    let queued = match start {
        Start::PowerOn | Start::Checkpointing(_) => 0,
        Start::Rewind { checkpoint, added } => {
            batch.push(format!("rewind {checkpoint}"), "Rewound to cycle ");
            added
        }
    };
    for event in &script.events[queued..] {
        if let When::Cycle(cycle) = event.when {
            batch.queue(cycle, event.action);
        }
    }
    if let Start::Checkpointing(every) = start {
        batch.push(format!("checkpoint-every {every}"), "Checkpoints every ");
    }
    // yaAGC keeps one stop cycle: the next frame, or the end of the run.
    let stop_at_next = |batch: &mut Batch, next_frame: Option<u64>| match next_frame {
        Some(frame) if frame <= script.max_cycles => batch.push(format!("until-cycle {frame} world"), ""),
        _ => batch.push(format!("until-cycle {}", script.max_cycles), ""),
    };
    stop_at_next(&mut batch, next_frame);
    batch.push("run".to_string(), "");

    let finish = loop {
        batch.push("info cycles".to_string(), "");
        let mut answers = batch.send(debugger)?;
        let cycles = answers.pop().expect("info cycles answers");
        let answer = answers.pop().expect("run or cont answers");
        let (cycle, timers) = parse_cycles(cycles.trim()).with_context(|| {
            format!(
                "`info cycles` answered {:?} (is .agc-tools stale? rerun scripts/install-agc-tools.sh)",
                cycles.trim()
            )
        })?;
        observation.cycles = cycle;
        // The frame's end: the world takes yaAGC's answer for it.
        let frame_end = world::parse_answer(&answer);
        if let (Some(world), Some(reply)) = (&mut world, &frame_end) {
            let (pulses, thrust) = stepped.take().context("a frame ended that the world never stepped")?;
            world.valves(scripted_channel(&script.events, 0o32, cycle));
            world.exchange(reply);
            world.antenna_command(reply.channel12);
            if let Some(value) = world.crew(scripted_channel(&script.events, 0o31, cycle)) {
                batch.act(Action::Inject { channel: 0o31, value });
            }
            observation
                .world
                .push(world.frame(pulses, world.cdus(), thrust, reply.thrust));
        } else if next_frame.is_some_and(|at| cycle >= at) && answer.contains("Stopped at cycle") {
            bail!(
                "a frame ended without the world's answer (is .agc-tools stale?): {}",
                answer.trim()
            );
        }
        // A breakpoint and the stop cycle can fall on the same instruction: yaAGC reports both.
        let label = breakpoint_label(&answer);
        let stopped = answer.contains("Stopped at cycle");
        if label.is_none() && !stopped {
            bail!("yaAGC stopped for no reason the harness knows: {}", answer.trim());
        }
        if let Some(label) = label {
            if label == GOJAM {
                observation.restarts.push(Restart { cycle, alarm: None });
            }
            if script.points.iter().any(|point| point == label) || Some(label) == stop {
                observation.hits.push(Hit {
                    label: label.to_string(),
                    cycle,
                    timers,
                });
            }
            if Some(label) == stop {
                observation.exit = Some(cycle);
                break batch;
            }
            let hits = |labels: &[String]| observation.hits.iter().filter(|h| labels.contains(&h.label)).count();
            for event in &script.events {
                match &event.when {
                    When::Cycle(_) => {}
                    When::Point { label: at, hit } => {
                        if at == label && hits(std::slice::from_ref(at)) == *hit {
                            batch.act(event.action);
                        }
                    }
                    When::Reached { labels, hit, after } => {
                        if labels.iter().any(|l| l == label) && hits(labels) == *hit {
                            if *after == 0 {
                                batch.act(event.action);
                            } else {
                                batch.queue(cycle + after, event.action);
                            }
                        }
                    }
                }
            }
        }
        if stopped {
            if cycle >= script.max_cycles {
                break batch;
            }
            if let (Some(world), Some(at)) = (&mut world, next_frame)
                && cycle >= at
            {
                let next = (cycle / world::FRAME + 1) * world::FRAME;
                stepped = Some(step_world(&mut batch, world, cycle, next));
                next_frame = Some(next);
            }
            stop_at_next(&mut batch, next_frame);
        }
        batch.push("cont".to_string(), "");
    };

    // What the last stop did, then the reads and `last`, in one batch.
    let mut batch = finish;
    let reads = batch.commands.len();
    for symbol in symbols {
        batch.push(format!("print {symbol}"), "");
    }
    for command in last {
        batch.push(command.clone(), "");
    }
    let mut answers = batch.send(debugger)?;
    let last = answers.split_off(answers.len() - last.len());
    for (symbol, answer) in symbols.iter().zip(&answers[reads..]) {
        let text = answer.trim().strip_prefix("$1 = ").unwrap_or("");
        let word =
            Word::parse_octal(text).map_err(|_| anyhow::anyhow!("can't read {symbol}: yaAGC answered {:?}", answer.trim()))?;
        observation.symbols.push((symbol.clone(), word));
    }
    Ok((observation, last))
}

/// At cycle `now`, where a frame ends: the `world` and `radar` exchanges for the world as it is,
/// then the world stepped to the frame's end at `to`, whose PIPA pulses the `world` exchange
/// sends, each at the cycle it accrues. Returns the pulses and the DPS's thrust for the frame.
fn step_world(batch: &mut Batch, world: &mut World, now: u64, to: u64) -> ([i32; 3], f64) {
    let [cx, cy, cz] = world.cdus();
    let radar = world.radar();
    let (pulses, thrust) = world.step(to);
    #[allow(clippy::cast_possible_wrap)]
    let from_now = |cycle: u64| cycle as i64 - now as i64;
    let [x, y, z] = std::array::from_fn(|axis| {
        let (first, last) = world.pulse_cycles()[axis];
        format!("{}:{}:{}", pulses[axis], from_now(first), from_now(last))
    });
    batch.push(format!("world {x},{y},{z} {cx:o},{cy:o},{cz:o}"), "World.");
    batch.push(radar.command(), "Radar CH12 ");
    (pulses, thrust)
}

/// Commands to send in one write, each with text its answer must contain (`""` for any).
#[derive(Default)]
struct Batch {
    commands: Vec<String>,
    expected: Vec<&'static str>,
}

impl Batch {
    fn push(&mut self, command: String, expected: &'static str) {
        self.commands.push(command);
        self.expected.push(expected);
    }

    fn act(&mut self, action: Action) {
        match action {
            Action::Gojam => self.push("gojam".to_string(), "GOJAM"),
            Action::Inject { channel, value } => self.push(format!("inject {channel:o} {value:o}"), "Injected"),
        }
    }

    /// `action` at the first instruction at or after `cycle`, without a stop there.
    fn queue(&mut self, cycle: u64, action: Action) {
        match action {
            Action::Gojam => self.push(format!("at-cycle {cycle} gojam"), "Queued"),
            Action::Inject { channel, value } => self.push(format!("at-cycle {cycle} inject {channel:o} {value:o}"), "Queued"),
        }
    }

    /// Sends the commands, empties the batch and returns their answers, once each answer has
    /// what it must.
    fn send(&mut self, debugger: &mut Debugger) -> anyhow::Result<Vec<String>> {
        let answers = debugger.commands(&self.commands)?;
        for ((command, expected), answer) in self.commands.iter().zip(&self.expected).zip(&answers) {
            if !answer.contains(expected) {
                bail!("`{command}` failed: {}", answer.trim());
            }
        }
        self.commands.clear();
        self.expected.clear();
        Ok(answers)
    }
}

fn parse_cycles(answer: &str) -> Option<(u64, u64)> {
    let (cycles, timers) = answer.strip_prefix("cycles = ")?.split_once(" timers = ")?;
    Some((cycles.parse().ok()?, timers.parse().ok()?))
}

/// The label in `Breakpoint 2, EXIT () at add.agc:141`.
fn breakpoint_label(answer: &str) -> Option<&str> {
    let line = answer.lines().find(|line| line.starts_with("Breakpoint "))?;
    let (_, rest) = line.split_once(", ")?;
    rest.split_whitespace().next()
}

/// What a run's `--io-log` holds.
#[derive(Debug, Default)]
struct Log {
    io: Vec<IoWrite>,
    trace: Vec<Step>,
    marks: Vec<Mark>,
}

/// Reads `--io-log` output: the writes, `cycle channel value`; with `trace` the steps,
/// `cycle @ Z BB channel7`; and with marks the arrivals,
/// `M index cycle stolen isr InIsr AllowInterrupt rupt word`. Counts are in decimal and the
/// channels, values, addresses, interrupt and word in octal.
fn parse_io_log(log: &str) -> anyhow::Result<Log> {
    let mut parsed = Log::default();
    for line in log.lines() {
        // A run logs lines by the hundred thousand: split them without allocating. More fields
        // than any line has (10) match no line.
        let mut words = [""; 10];
        let mut count = 0;
        for (slot, word) in words.iter_mut().zip(line.split_ascii_whitespace()) {
            *slot = word;
            count += 1;
        }
        let fields = &words[..count];
        let octal = |field: &str| u16::from_str_radix(field, 8).ok();
        let flag = |field: &str| match field {
            "0" => Some(false),
            "1" => Some(true),
            _ => None,
        };
        let ok = match *fields {
            ["M", index, cycle, stolen, isr, in_isr, allowed, rupt, word] => (|| {
                parsed.marks.push(Mark {
                    index: index.parse().ok()?,
                    cycle: cycle.parse().ok()?,
                    stolen: stolen.parse().ok()?,
                    isr: isr.parse().ok()?,
                    rupt: if flag(in_isr)? {
                        Some(u8::from_str_radix(rupt, 8).ok()?)
                    } else {
                        None
                    },
                    interrupts_allowed: flag(allowed)?,
                    word: octal(word)?,
                });
                Some(())
            })(),
            [cycle, "@", z, bb, channel7] => (|| {
                parsed.trace.push(Step {
                    cycle: cycle.parse().ok()?,
                    place: Place::new(octal(z)?, octal(bb)?, octal(channel7)?),
                });
                Some(())
            })(),
            [cycle, channel, value] => (|| {
                parsed.io.push(IoWrite {
                    cycle: cycle.parse().ok()?,
                    channel: octal(channel)?,
                    value: octal(value)?,
                });
                Some(())
            })(),
            _ => None,
        };
        ok.with_context(|| format!("bad --io-log line {line:?}"))?;
    }
    Ok(parsed)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reads_breakpoint_labels() {
        let answer = "[New Thread 11]\n[Switching to Thread 11]\nBreakpoint 2, EXIT () at add.agc:141\n\
                      141\tEXIT\t\tCS\tNEWJOB\n";
        assert_eq!(breakpoint_label(answer), Some(EXIT));
        assert_eq!(breakpoint_label("Stopped at cycle 200.\n"), None);
    }

    #[test]
    fn reads_io_log() {
        let Log {
            io: writes,
            trace: steps,
            marks,
        } = parse_io_log("36 5 00000\n40 @ 2050 24003 0\nM 3 100 4 20 1 0 5 7\n120 10 12345\n").unwrap();
        assert_eq!(
            writes[1],
            IoWrite {
                cycle: 120,
                channel: 0o10,
                value: 0o12345
            }
        );
        assert_eq!(
            steps,
            [Step {
                cycle: 40,
                place: Place { bank: 0o12, z: 0o2050 }
            }]
        );
        assert_eq!(
            marks,
            [Mark {
                index: 3,
                cycle: 100,
                stolen: 4,
                isr: 20,
                rupt: Some(5),
                interrupts_allowed: false,
                word: 7
            }]
        );
        assert!(parse_io_log("36 5\n").is_err());
        assert!(parse_io_log("M 3 100 4 20 2 0 5 7\n").is_err());
        // In an interrupt, the interrupt must be one.
        assert!(parse_io_log("M 3 100 4 20 1 0 9 7\n").is_err());
        assert_eq!(parse_io_log("M 3 100 4 20 0 1 9 7\n").unwrap().marks[0].rupt, None);
    }

    #[test]
    fn parses_info_cycles() {
        assert_eq!(parse_cycles("cycles = 774 timers = 3"), Some((774, 3)));
        assert_eq!(parse_cycles("cycles = 774"), None);
    }

    #[test]
    fn measures_between_points() {
        let observation = Observation {
            hits: ["A", "B", "A", "B"]
                .iter()
                .zip([(10, 0), (16, 1), (30, 2), (40, 4)])
                .map(|(label, (cycle, timers))| Hit {
                    label: label.to_string(),
                    cycle,
                    timers,
                })
                .collect(),
            ..Default::default()
        };
        assert_eq!(observation.cycles_between("A", "B"), Some(6));
        assert_eq!(observation.code_cycles_between("A", "B"), Some(5));
        assert_eq!(observation.cycles_between("B", "C"), None);
    }

    #[test]
    fn converts_agc_seconds() {
        assert_eq!(cycles(1.5), 128000);
    }
}

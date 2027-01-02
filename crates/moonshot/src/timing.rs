//! A run's marks against the compiler's bounds (proposal timing, 5.3–5.5): every interval
//! between two marks must take at most its piece's bound, every segment at most its WCET, and
//! every inhibited stretch at most its bound, with no interrupt inside it.
//!
//! yaAGC logs each arrival at a mark ([`harness::Mark`]). The marks are cut into contexts: the
//! jobs, whose marks come outside interrupts, each logging `CURJOB`, and each interrupt's run. A
//! job's interval is its cycles less those counter increments stole and those interrupts took; an
//! interrupt's, less those stolen.
//!
//! A restart ends every measure under way, as the run's end does, and checking starts afresh after
//! it: the runtime's restart code, from the GOJAM to each job's resumed start, is the runtime's.
//!
//! - Two marks of the same job in a row are a piece, which must take at most its bound. One the
//!   analysis has no piece for fails, unless the first mark is a runtime call that may not come
//!   back (a sleep, a leave) and the second a segment's start: the job went out and came back in.
//! - A yield that switches jobs runs from the yielding job's call to the next job's first mark:
//!   it must take at most the switch ([`Timing::switch`]), and isn't the segment's. Another
//!   switch must follow a call that may leave or sleep, or an interrupt in the job's last two
//!   intervals (or, from the first job mark after a restart, since the restart): an interrupt's select that stops the job sends its `RESUME` to `OWNEND` (`RSMEND`),
//!   which yaAGC logs as an arrival at the mark the job was interrupted before. A job may also
//!   give way inside interpretive code (between two ops, at `DANZIG`): from its `INTPRET` call
//!   to the next job's first mark takes at most the call's piece and the switch. It may also
//!   give way to itself: a wake sets `NEWJOB` whatever the woken job's priority, so its piece may
//!   take a switch more (two with an interrupt in it), which isn't the segment's.
//! - A segment's measure is the sum of its job's intervals from its start to where it ends: the
//!   next start, or a switch to another job. It must take at most the segment's WCET. One a restart
//!   or the run's end cuts short is listed apart, and isn't measured.
//! - An inhibited stretch runs from its `INHINT`'s mark to its `RELINT`'s, or to the return of a
//!   call that lets interrupts in. It must take at most its bound, every mark in it must log
//!   interrupts held off, and no interrupt may run in it. One that ends in the runtime, where the
//!   job leaves or sleeps, is checked for interrupts up to its call, and isn't timed.
//!
//! The runtime's code between marks is checked only as a call's piece, from the call to its return.

use std::collections::{BTreeMap, BTreeSet, HashMap};

use agc::runtime::Symbol;
use compiler::{
    Compilation,
    analysis::wcet::{MarkId, MarkKind, Segment, SegmentId, SegmentKind, Timing, WorstStep},
    interface::{Behaviour, Call, Interrupts, interface},
};
use harness::{Mark, Marks, Observation, Rope, Script};
use syntax::index::Idx;

/// The erasable word each mark logs: the job that ran it.
pub const MARK_WORD: &str = "CURJOB";

/// `script`, logging `c`'s marks, whose file it writes beside `rope`: a run of it can be
/// [`check`]ed.
pub fn marked(c: &Compilation, rope: &Rope, script: Script) -> Result<Script, String> {
    let file = rope.path.with_file_name("marks.txt");
    std::fs::write(&file, c.mark_file()).map_err(|e| format!("writing {}: {e}", file.display()))?;
    Ok(script.marked(Marks {
        file,
        word: Some(MARK_WORD.to_string()),
    }))
}

/// What a run measured, each the largest of its kind.
#[derive(Debug, Default, Clone, PartialEq, Eq)]
pub struct Measured {
    /// Each piece's time, by its marks.
    pub pieces: BTreeMap<(MarkId, MarkId), u64>,
    /// Each segment's measure, by the segment.
    pub segments: BTreeMap<SegmentId, u64>,
    /// Each yield that switched jobs, by its call's mark: from the call to the next job's first mark.
    pub yields: BTreeMap<MarkId, u64>,
    /// Each inhibited stretch that was timed, by its `INHINT`'s mark.
    pub stretches: BTreeMap<MarkId, u64>,
    /// Each measure a restart or the run's end cut short, with what it had summed.
    pub cut_short: BTreeMap<SegmentId, u64>,
    /// The segments whose start the run reached only after its first restart.
    pub restart_only: BTreeSet<SegmentId>,
}

/// A measure under way: from a segment's start, the time of its job's intervals so far.
struct Open {
    segment: SegmentId,
    bound: u64,
    sum: u64,
}

/// An inhibited stretch under way, from its `INHINT`'s mark.
struct Inhibited {
    start: Mark,
    id: MarkId,
    bound: Option<u64>,
    /// The stretch's last mark so far.
    last: MarkId,
}

struct Checker<'a> {
    c: &'a Compilation,
    timing: &'a Timing,
    /// What each mark is, by its index: worked out once, as a run arrives at marks by the
    /// hundred thousand.
    marks: Vec<MarkFacts>,
    open: SmallMap<Context, Open>,
    stretch: Option<Inhibited>,
    measured: Measured,
}

struct MarkFacts {
    /// The worst segment that starts at the mark: it bounds the measure.
    start: Option<SegmentId>,
    /// A stretch's `INHINT` mark: the stretch's bound.
    inhibit: Option<Option<u64>>,
    /// The runtime calls the mark makes, with their entries.
    calls: Result<Vec<(Symbol, &'static Call)>, String>,
    /// If the mark is a yield's call, the yield.
    yielded: Option<Symbol>,
}

/// A map with a handful of keys (a run's contexts), searched in order.
struct SmallMap<K, V>(Vec<(K, V)>);

impl<K: PartialEq + Copy, V> SmallMap<K, V> {
    fn new() -> Self {
        Self(Vec::new())
    }

    fn get(&self, key: &K) -> Option<&V> {
        self.0.iter().find(|(k, _)| k == key).map(|(_, v)| v)
    }

    fn get_mut(&mut self, key: &K) -> Option<&mut V> {
        self.0.iter_mut().find(|(k, _)| k == key).map(|(_, v)| v)
    }

    fn insert(&mut self, key: K, value: V) {
        match self.get_mut(&key) {
            Some(v) => *v = value,
            None => self.0.push((key, value)),
        }
    }

    fn remove(&mut self, key: &K) -> Option<V> {
        let i = self.0.iter().position(|(k, _)| k == key)?;
        Some(self.0.swap_remove(i).1)
    }

    fn clear(&mut self) {
        self.0.clear();
    }

    fn keys(&self) -> impl Iterator<Item = K> + '_ {
        self.0.iter().map(|(k, _)| *k)
    }
}

/// A run's context: a job, by its `CURJOB`, or an interrupt, by its number.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum Context {
    Job(u16),
    Interrupt(u8),
}

/// `later − earlier` of one of a mark's counters, which only go up.
fn delta(later: u64, earlier: u64, what: &str) -> Result<u64, String> {
    later
        .checked_sub(earlier)
        .ok_or_else(|| format!("yaAGC's {what} went back from {earlier} to {later} between two marks"))
}

/// A job's time from mark `a` to mark `b`: cycles, less those stolen and those interrupts took.
fn job_time(a: &Mark, b: &Mark) -> Result<u64, String> {
    let busy = delta(b.cycle, a.cycle, "cycle count")? - delta(b.stolen, a.stolen, "stolen count")?;
    busy.checked_sub(delta(b.isr, a.isr, "interrupt count")?)
        .ok_or_else(|| format!("yaAGC's counts between two marks are more than their cycles ({a:?}, {b:?})"))
}

/// An interrupt's time from mark `a` to mark `b`: cycles, less those stolen.
fn interrupt_time(a: &Mark, b: &Mark) -> Result<u64, String> {
    delta(b.cycle, a.cycle, "cycle count")?
        .checked_sub(delta(b.stolen, a.stolen, "stolen count")?)
        .ok_or_else(|| format!("yaAGC's stolen count between two marks is more than their cycles ({a:?}, {b:?})"))
}

/// Checks `observation`'s marks against `c`'s bounds, and says what it measured, or the first
/// interval, measure or stretch over its bound.
pub fn check(c: &Compilation, observation: &Observation) -> Result<Measured, String> {
    let Some(timing) = c.timing() else {
        return Ok(Measured::default());
    };
    let mut marks: Vec<MarkFacts> = timing
        .marks
        .iter_enumerated()
        .map(|(id, m)| MarkFacts {
            start: None,
            inhibit: None,
            calls: m
                .kinds
                .iter()
                .filter_map(|kind| match kind {
                    MarkKind::Call(s) => Some(
                        interface()
                            .call(*s)
                            .map(|call| (*s, call))
                            .ok_or_else(|| format!("{} calls {s}, which the interface hasn't", c.mark_name(id))),
                    ),
                    _ => None,
                })
                .collect(),
            yielded: yielded(timing, id),
        })
        .collect();
    let mark_at: HashMap<_, _> = timing.marks.iter_enumerated().map(|(id, m)| (m.at, id)).collect();
    for (id, s) in timing.segments.iter_enumerated() {
        if s.kind == SegmentKind::Sub {
            continue;
        }
        let Some(&mark) = mark_at.get(&s.start) else { continue };
        let start = &mut marks[mark.index()].start;
        match *start {
            Some(other) if from_start(&timing.segments[other]) >= from_start(s) => {}
            _ => *start = Some(id),
        }
    }
    for s in &timing.stretches {
        if let Some(&mark) = mark_at.get(&s.start) {
            marks[mark.index()].inhibit = Some(s.wcet.map(|w| w.get()));
        }
    }
    let mut checker = Checker {
        c,
        timing,
        marks,
        open: SmallMap::new(),
        stretch: None,
        measured: Measured::default(),
    };
    let first_restart = observation.restarts.first().map_or(u64::MAX, |r| r.cycle);
    let mut restarts = observation.restarts.iter().map(|r| r.cycle).peekable();
    let mut job: Option<&Mark> = None;
    let mut interrupt: SmallMap<u8, &Mark> = SmallMap::new();
    let mut last: SmallMap<Context, MarkId> = SmallMap::new();
    let mut before: BTreeSet<SegmentId> = BTreeSet::new();
    let mut after: BTreeSet<SegmentId> = BTreeSet::new();
    let mut restarting = false;
    // The `isr` at the restart: the resumed start an interrupt came before may be its `RESUME`
    // to `OWNEND`, as a select's step of the job's row in it sends it there.
    let mut restart_isr = 0;
    // An interrupt came just before the last job mark, which may be its `RESUME` to `OWNEND`.
    let mut stoppable = false;
    for mark in &observation.marks {
        // A restart ends every measure under way, and the runtime's restart code runs up to the
        // first job's resumed start: its marks (the saves `REDOSAVS` reruns, under whatever
        // `CURJOB` held) aren't a job's. Checking goes on afresh from that start.
        if restarts.next_if(|&r| r <= mark.cycle).is_some() {
            while restarts.next_if(|&r| r <= mark.cycle).is_some() {}
            checker.end_all(&last)?;
            checker.stretch = None;
            job = None;
            stoppable = false;
            interrupt.clear();
            last.clear();
            restarting = true;
            restart_isr = mark.isr;
        }
        let id = checker.id(mark)?;
        if let Some(segment) = checker.marks[id.index()].start {
            if mark.cycle < first_restart { &mut before } else { &mut after }.insert(segment);
        }
        if restarting {
            if mark.rupt.is_some() || !checker.kinds(id).contains(&MarkKind::Start) {
                continue;
            }
            restarting = false;
            stoppable = mark.isr != restart_isr;
        }
        checker.inhibited(mark, id)?;
        match mark.rupt {
            None => {
                let at = Context::Job(mark.word);
                if let Some(last) = job {
                    let time = job_time(last, mark)?;
                    let from = Context::Job(last.word);
                    let interrupted = mark.isr != last.isr;
                    checker.interval(from, checker.id(last)?, at, id, time, interrupted || stoppable)?;
                    stoppable = interrupted && from == at;
                }
                checker.arrive(at, id)?;
                last.insert(at, id);
                job = Some(mark);
            }
            Some(rupt) => {
                let at = Context::Interrupt(rupt);
                // An interrupt's run is the marks with its `isr`, which only its `RESUME` moves.
                match interrupt.get(&rupt) {
                    Some(last) if last.isr == mark.isr => {
                        let time = interrupt_time(last, mark)?;
                        checker.interval(at, checker.id(last)?, at, id, time, false)?;
                    }
                    _ => checker.close(at)?,
                }
                checker.arrive(at, id)?;
                last.insert(at, id);
                interrupt.insert(rupt, mark);
            }
        }
    }
    checker.end_all(&last)?;
    checker.measured.restart_only = after.difference(&before).copied().collect();
    Ok(checker.measured)
}

impl Checker<'_> {
    /// The run ends or restarts: a measure whose last mark (in `last`) went out of its code ended
    /// there; any other is cut short.
    fn end_all(&mut self, last: &SmallMap<Context, MarkId>) -> Result<(), String> {
        let open: Vec<Context> = self.open.keys().collect();
        for context in open {
            if self.goes_out(*last.get(&context).expect("an open measure's context has a last mark"))? {
                self.close(context)?;
            } else {
                self.cut_short(context)?;
            }
        }
        Ok(())
    }

    fn id(&self, mark: &Mark) -> Result<MarkId, String> {
        let id = MarkId::new(mark.index as usize);
        if id.index() < self.timing.marks.len() {
            Ok(id)
        } else {
            Err(format!("yaAGC logged mark {}, which the build doesn't have", mark.index))
        }
    }

    fn kinds(&self, id: MarkId) -> &[MarkKind] {
        &self.timing.marks[id].kinds
    }

    /// The runtime calls mark `id` makes, with their entries.
    fn calls(&self, id: MarkId) -> Result<&[(Symbol, &'static Call)], String> {
        self.marks[id.index()].calls.as_deref().map_err(Clone::clone)
    }

    /// Whether mark `a` is a runtime call that may not come back to the code after it. A yield
    /// comes back, to its return: the segment goes on past it.
    fn goes_out(&self, a: MarkId) -> Result<bool, String> {
        Ok(self
            .calls(a)?
            .iter()
            .any(|(_, c)| !matches!(c.behaviour, Behaviour::Returns(_) | Behaviour::Yields(_))))
    }

    /// The interval from mark `a` in context `from` to mark `b` in `to`, which took `time`, with
    /// an interrupt between them if `interrupted`.
    fn interval(&mut self, from: Context, a: MarkId, to: Context, b: MarkId, time: u64, interrupted: bool) -> Result<(), String> {
        let name = |id| self.c.mark_name(id);
        // A yield's call to another job's mark, or back to its own return: a switch, the released
        // job's, not the segment's.
        if let Some(s) = self.marks[a.index()].yielded
            && (from != to || self.kinds(b).contains(&MarkKind::Return(s)))
        {
            let bound = self.timing.switch.get();
            let most = self.measured.yields.entry(a).or_default();
            *most = (*most).max(time);
            if time > bound {
                return Err(format!("yield {} → {}: measured {time} > static {bound}", name(a), name(b)));
            }
            return Ok(());
        }
        if from == to {
            if let Some(&bound) = self.timing.pieces.get(&(a, b)) {
                let bound = bound.get();
                // A wake sets NEWJOB, whatever the woken job's priority, and the first DANZIG
                // after it yields: the scheduler may pick this job again, with no other job's
                // mark between. That yield is a switch, the woken job's (as a `CHANG1` back to its
                // own return), not the segment's: one for a wake before the region, and one more
                // for an interrupt in it.
                let yields = if self.calls(a)?.iter().any(|(_, c)| c.interp) {
                    1 + u64::from(interrupted)
                } else {
                    0
                };
                let most = bound + yields * self.timing.switch.get();
                if time > most {
                    return Err(format!("piece {} → {}: measured {time} > static {most}", name(a), name(b)));
                }
                let most = self.measured.pieces.entry((a, b)).or_default();
                *most = (*most).max(time.min(bound));
                if let Some(open) = self.open.get_mut(&from) {
                    open.sum += time.min(bound);
                }
                return Ok(());
            }
            // The job went out at a call that may not come back, and came back in at a start.
            if self.goes_out(a)? && self.kinds(b).contains(&MarkKind::Start) {
                return self.close(from);
            }
            return Err(format!("unknown piece {} → {} (measured {time})", name(a), name(b)));
        }
        // Another job's mark from inside interpretive code: the interpreter gave way between two
        // ops (`CHANG2` at `DANZIG`). It ran at most the call's piece before, then the switch; the
        // segment goes on at the return, as past a yield.
        if self.calls(a)?.iter().any(|(_, c)| c.interp) {
            let piece = self
                .timing
                .pieces
                .range((a, MarkId::new(0))..)
                .take_while(|((x, _), _)| *x == a);
            let bound = piece.map(|(_, m)| m.get()).max().unwrap_or(0) + self.timing.switch.get();
            if time > bound {
                return Err(format!(
                    "switch inside {} → {}: measured {time} > static {bound}",
                    name(a),
                    name(b)
                ));
            }
            return Ok(());
        }
        // Another job's mark: the last job left.
        let leaves = self.calls(a)?.iter().any(|(_, c)| {
            matches!(
                c.behaviour,
                Behaviour::Leaves(_) | Behaviour::Sleeps(_) | Behaviour::ReturnsOrLeaves { .. } | Behaviour::DependsOnError(_)
            )
        });
        if leaves || interrupted {
            return self.close(from);
        }
        Err(format!(
            "switch {} → {}: another job ran, though the first neither leaves, sleeps nor yields and no interrupt came",
            name(a),
            name(b)
        ))
    }

    /// Arriving at `mark` (`id`): the stretch under way goes on, ends or fails, and a stretch's
    /// `INHINT` in a job opens one.
    fn inhibited(&mut self, mark: &Mark, id: MarkId) -> Result<(), String> {
        if let Some(open) = self.stretch.take() {
            let name = |id| self.c.mark_name(id);
            let same = mark.rupt.is_none() && mark.word == open.start.word;
            if same && !mark.interrupts_allowed {
                if mark.isr != open.start.isr {
                    return Err(format!(
                        "stretch from {}: an interrupt ran inside it, before {}",
                        name(open.id),
                        name(id)
                    ));
                }
                if self.kinds(id).contains(&MarkKind::Relint) {
                    self.stretch_time(&open, interrupt_time(&open.start, mark)?)?;
                } else {
                    self.stretch = Some(Inhibited { last: id, ..open });
                }
            } else {
                // Interrupts let in, or another context ran: only a call into the runtime may have,
                // as the analysis's walk has it. Back at its return, one that releases; elsewhere,
                // one that releases or may go to another job.
                let calls = self.calls(open.last)?;
                let back: Vec<&Call> = calls
                    .iter()
                    .filter(|(s, _)| same && self.kinds(id).contains(&MarkKind::Return(*s)))
                    .map(|(_, c)| *c)
                    .collect();
                let releases = |c: &Call| c.interrupts == Some(Interrupts::Releases);
                let lets_in = if back.is_empty() {
                    calls.iter().any(|(_, c)| {
                        releases(c)
                            || matches!(
                                c.behaviour,
                                Behaviour::Leaves(_)
                                    | Behaviour::Yields(_)
                                    | Behaviour::Sleeps(_)
                                    | Behaviour::ReturnsOrLeaves { .. }
                            )
                    })
                } else {
                    back.iter().any(|c| releases(c))
                };
                if !lets_in {
                    let what = if same { "interrupts allowed" } else { "another context ran" };
                    return Err(format!(
                        "stretch from {}: {what} at {}, after {}, before its RELINT",
                        name(open.id),
                        name(id),
                        name(open.last)
                    ));
                }
                // Timed where a call came back to the job; after a sleep or a yield other code
                // may have run between, which the stretch doesn't bound.
                let timed = back
                    .iter()
                    .any(|c| releases(c) && !matches!(c.behaviour, Behaviour::Yields(_) | Behaviour::Sleeps(_)));
                if timed {
                    self.stretch_time(&open, job_time(&open.start, mark)?)?;
                }
            }
        }
        if self.stretch.is_none()
            && mark.rupt.is_none()
            && let Some(bound) = self.marks[id.index()].inhibit
        {
            self.stretch = Some(Inhibited {
                start: *mark,
                id,
                bound,
                last: id,
            });
        }
        Ok(())
    }

    fn stretch_time(&mut self, open: &Inhibited, time: u64) -> Result<(), String> {
        if let Some(bound) = open.bound
            && time > bound
        {
            return Err(format!(
                "stretch from {}: measured {time} > static {bound}",
                self.c.mark_name(open.id)
            ));
        }
        let most = self.measured.stretches.entry(open.id).or_default();
        *most = (*most).max(time);
        Ok(())
    }

    /// Arriving at mark `id` in `context`: a segment's start ends the measure before it and opens
    /// its own.
    fn arrive(&mut self, context: Context, id: MarkId) -> Result<(), String> {
        let Some(segment) = self.marks[id.index()].start else {
            return Ok(());
        };
        self.close(context)?;
        let bound = from_start(&self.timing.segments[segment]);
        self.open.insert(context, Open { segment, bound, sum: 0 });
        Ok(())
    }

    /// The measure in `context` ends: it must be within its bound.
    fn close(&mut self, context: Context) -> Result<(), String> {
        let Some(open) = self.within(context)? else {
            return Ok(());
        };
        let most = self.measured.segments.entry(open.segment).or_default();
        *most = (*most).max(open.sum);
        Ok(())
    }

    /// The measure in `context` is cut short: still within its bound, but not a measure.
    fn cut_short(&mut self, context: Context) -> Result<(), String> {
        let Some(open) = self.within(context)? else {
            return Ok(());
        };
        let most = self.measured.cut_short.entry(open.segment).or_default();
        *most = (*most).max(open.sum);
        Ok(())
    }

    fn within(&mut self, context: Context) -> Result<Option<Open>, String> {
        let Some(open) = self.open.remove(&context) else {
            return Ok(None);
        };
        if open.sum > open.bound {
            return Err(format!(
                "segment {}: measured {} > static {}",
                self.c.segment_name(open.segment),
                open.sum,
                open.bound
            ));
        }
        Ok(Some(open))
    }
}

/// Segment `s`'s bound from its start mark: its WCET, less the dispatch into it, which runs before.
fn from_start(s: &Segment) -> u64 {
    match s.worst.first() {
        Some(WorstStep::Dispatch(dispatch)) => s.wcet.get() - dispatch.get(),
        _ => s.wcet.get(),
    }
}

/// If mark `a` is a yield's call, the yield: from it to another job's mark is a switch,
/// [`Timing::switch`].
fn yielded(timing: &Timing, a: MarkId) -> Option<Symbol> {
    timing.marks[a].kinds.iter().find_map(|k| match k {
        MarkKind::Call(s)
            if interface()
                .call(*s)
                .is_some_and(|c| matches!(c.behaviour, Behaviour::Yields(_))) =>
        {
            Some(*s)
        }
        _ => None,
    })
}

/// The coverage file of one run (proposal timing, 5.5): each segment, piece, switching yield and
/// inhibited stretch with its bound and the most it measured, `null` where the run never reached
/// it. A segment the run reached only cut short, or only after its first restart, says so.
#[must_use]
pub fn coverage(c: &Compilation, run: &str, measured: &Measured) -> String {
    let Some(timing) = c.timing() else {
        return format!(
            "{{\"run\": {}, \"segments\": [], \"pieces\": [], \"yields\": [], \"stretches\": []}}\n",
            json(run)
        );
    };
    let most = |m: Option<&u64>| m.map_or("null".to_string(), u64::to_string);
    let segments: Vec<String> = timing
        .segments
        .iter_enumerated()
        .filter(|(_, s)| s.kind != SegmentKind::Sub)
        .map(|(id, s)| {
            format!(
                "    {{\"segment\": {}, \"static\": {}, \"measured\": {}, \"cut_short\": {}, \"restart_only\": {}}}",
                json(&c.segment_name(id)),
                s.wcet.get(),
                most(measured.segments.get(&id)),
                most(measured.cut_short.get(&id)),
                measured.restart_only.contains(&id)
            )
        })
        .collect();
    let pieces: Vec<String> = timing
        .pieces
        .iter()
        .map(|(&(a, b), mct)| {
            format!(
                "    {{\"from\": {}, \"to\": {}, \"static\": {}, \"measured\": {}}}",
                json(&c.mark_name(a)),
                json(&c.mark_name(b)),
                mct.get(),
                most(measured.pieces.get(&(a, b)))
            )
        })
        .collect();
    let yields: Vec<String> = timing
        .marks
        .iter_enumerated()
        .filter_map(|(a, _)| {
            yielded(timing, a)?;
            let bound = timing.switch.get();
            Some(format!(
                "    {{\"yield\": {}, \"static\": {bound}, \"measured\": {}}}",
                json(&c.mark_name(a)),
                most(measured.yields.get(&a))
            ))
        })
        .collect();
    let mark_at: HashMap<_, _> = timing.marks.iter_enumerated().map(|(id, m)| (m.at, id)).collect();
    let stretches: Vec<String> = timing
        .stretches
        .iter()
        .filter_map(|s| {
            let a = *mark_at.get(&s.start)?;
            Some(format!(
                "    {{\"stretch\": {}, \"static\": {}, \"measured\": {}}}",
                json(&c.mark_name(a)),
                most(s.wcet.map(|w| w.get()).as_ref()),
                most(measured.stretches.get(&a))
            ))
        })
        .collect();
    format!(
        "{{\n  \"run\": {},\n  \"segments\": [\n{}\n  ],\n  \"pieces\": [\n{}\n  ],\n  \"yields\": [\n{}\n  ],\n  \"stretches\": [\n{}\n  ]\n}}\n",
        json(run),
        segments.join(",\n"),
        pieces.join(",\n"),
        yields.join(",\n"),
        stretches.join(",\n")
    )
}

/// `text` as a JSON string.
fn json(text: &str) -> String {
    let mut out = String::from("\"");
    for ch in text.chars() {
        match ch {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            c if u32::from(c) < 0x20 => out.push_str(&format!("\\u{:04x}", u32::from(c))),
            c => out.push(c),
        }
    }
    out.push('"');
    out
}

#[cfg(test)]
mod tests {
    use harness::oracle::Restart;

    use super::*;

    /// From `main`'s `CHANG1` return (every program has the DSKY job too, so a state starts with a
    /// phase change) to `exit_with`'s `TC EXIT` is one piece, of 29 MCT: the call to `test` and its
    /// return, then `exit_with` reading its `value` by reference, in `main`'s temporary.
    const PROGRAM: &str = "
state main () {
    $tests::exit_with(value: test());
    done;
}

sub test() -> int {
    return 5678;
}
";
    const PIECE: u64 = 29;

    fn compiled() -> Compilation {
        crate::compile_source(
            "main.moon",
            PROGRAM,
            crate::Options {
                poison: true,
                ..crate::Options::default()
            },
        )
    }

    /// The mark whose name starts with `name`.
    fn mark(c: &Compilation, name: &str) -> u32 {
        let timing = c.timing().unwrap();
        let (id, _) = timing
            .marks
            .iter_enumerated()
            .find(|(id, _)| c.mark_name(*id).starts_with(name))
            .unwrap_or_else(|| panic!("no mark {name}"));
        u32::try_from(id.index()).unwrap()
    }

    /// An arrival at `index` in MAIN (`CURJOB` 1), outside interrupts.
    fn at(index: u32, cycle: u64, stolen: u64, isr: u64) -> Mark {
        Mark {
            index,
            cycle,
            stolen,
            isr,
            rupt: None,
            interrupts_allowed: true,
            word: 1,
        }
    }

    fn run(marks: Vec<Mark>) -> Observation {
        Observation {
            marks,
            ..Observation::default()
        }
    }

    /// `main`'s way to its `CHANG1` return, from `cycle`, each piece at its bound and the phase
    /// change taking 1: the marks, the cycle it returns at, and the piece before the call.
    fn lead(c: &Compilation, cycle: u64) -> (Vec<Mark>, u64, u64) {
        let (begin, call, back) = (
            mark(c, "main i0 (start)"),
            mark(c, "main i0+3 (CHANG1 call)"),
            mark(c, "main i0+4 (CHANG1 return)"),
        );
        let piece = c.timing().unwrap().pieces[&(MarkId::new(begin as usize), MarkId::new(call as usize))].get();
        let marks = vec![
            at(begin, cycle, 0, 0),
            at(call, cycle + piece, 0, 0),
            at(back, cycle + piece + 1, 0, 0),
        ];
        (marks, cycle + piece + 1, piece)
    }

    #[test]
    fn a_piece_at_its_bound_passes_and_one_over_fails() {
        let c = compiled();
        let (start, exit) = (mark(&c, "main i0+4 (CHANG1 return)"), mark(&c, "$tests::exit_with"));
        let with_exit = |late: u64| {
            let (mut marks, back, _) = lead(&c, 100);
            marks.push(at(exit, back + PIECE + late, 0, 0));
            run(marks)
        };
        let measured = check(&c, &with_exit(0)).unwrap();
        let key = (MarkId::new(start as usize), MarkId::new(exit as usize));
        assert_eq!(measured.pieces.get(&key), Some(&PIECE));
        assert_eq!(c.timing().unwrap().pieces[&key].get(), PIECE);
        let (_, _, before) = lead(&c, 100);
        assert_eq!(measured.segments.values().copied().collect::<Vec<_>>(), [before + PIECE]);
        assert_eq!(
            check(&c, &with_exit(1)),
            Err(format!(
                "piece main i0+4 (CHANG1 return) → $tests::exit_with i2+3 (EXIT call): measured {} > static {PIECE}",
                PIECE + 1
            ))
        );
    }

    #[test]
    fn what_counters_and_interrupts_took_is_not_the_piece_s() {
        let c = compiled();
        let (start, exit) = (mark(&c, "main i0+4 (CHANG1 return)"), mark(&c, "$tests::exit_with"));
        let marks = vec![at(start, 100, 3, 50), at(exit, 100 + PIECE + 4 + 20, 7, 70)];
        assert!(check(&c, &run(marks)).is_ok());
    }

    #[test]
    fn a_way_the_analysis_never_took_fails_unless_a_call_may_not_return() {
        let c = compiled();
        let (start, exit) = (mark(&c, "main i0 (start)"), mark(&c, "$tests::exit_with"));
        assert_eq!(
            check(&c, &run(vec![at(start, 100, 0, 0), at(start, 110, 0, 0)])),
            Err("unknown piece main i0 (start) → main i0 (start) (measured 10)".to_string())
        );
        // After `EXIT`, which leaves, the runtime ran: nothing bounds the way to the next mark.
        assert!(check(&c, &run(vec![at(exit, 100, 0, 0), at(start, 110, 0, 0)])).is_ok());
    }

    #[test]
    fn a_way_out_must_come_back_in_at_a_start() {
        let c = compiled();
        let exit = mark(&c, "$tests::exit_with");
        assert_eq!(
            check(&c, &run(vec![at(exit, 100, 0, 0), at(exit, 110, 0, 0)])),
            Err(format!(
                "unknown piece {0} → {0} (measured 10)",
                "$tests::exit_with i2+3 (EXIT call)"
            ))
        );
    }

    #[test]
    fn another_job_runs_only_after_a_way_out_or_an_interrupt() {
        let c = compiled();
        let start = mark(&c, "main i0 (start)");
        let other = Mark {
            word: 2,
            ..at(start, 110, 0, 0)
        };
        assert_eq!(
            check(&c, &run(vec![at(start, 100, 0, 0), other])),
            Err(
                "switch main i0 (start) → main i0 (start): another job ran, though the first neither leaves, \
                 sleeps nor yields and no interrupt came"
                    .to_string()
            )
        );
        assert!(check(&c, &run(vec![at(start, 100, 0, 0), Mark { isr: 5, ..other }])).is_ok());
    }

    /// A piece that calls the interpreter may take one switch more, or two with an interrupt in
    /// it: a wake sets NEWJOB whatever the woken job's priority, and the first DANZIG yields, maybe
    /// back to this job with no mark between. It counts only its bound.
    #[test]
    fn an_interpretive_piece_may_take_the_yield_a_wake_makes() {
        let c = crate::compile_source(
            "interp.moon",
            "
var v: vec<dp<B10>> = [1.0, 2.0, 3.0];

state main () {
    $tests::exit_with(value: length());
    done;
}

sub length() -> int {
    let w = v;
    return saturate(abs(w) as int);
}
",
            crate::Options::default(),
        );
        let timing = c.timing().unwrap();
        let (&(a, b), bound) = timing
            .pieces
            .iter()
            .find(|((a, _), _)| c.mark_name(*a).contains("(INTPRET call)"))
            .expect("a piece from an INTPRET call");
        let (bound, switch) = (bound.get(), timing.switch.get());
        let (a, b) = (u32::try_from(a.index()).unwrap(), u32::try_from(b.index()).unwrap());
        // Taking `time`, past `isr` cycles of interrupts.
        let piece = |time, isr| run(vec![at(a, 100, 0, 0), at(b, 100 + time + isr, 0, isr)]);
        let measured = check(&c, &piece(bound + switch, 0)).unwrap();
        assert_eq!(measured.pieces.values().copied().collect::<Vec<_>>(), [bound]);
        let over = check(&c, &piece(bound + switch + 1, 0)).unwrap_err();
        assert!(
            over.ends_with(&format!("measured {} > static {}", bound + switch + 1, bound + switch)),
            "{over}"
        );
        assert!(check(&c, &piece(bound + 2 * switch, 50)).is_ok());
        assert!(check(&c, &piece(bound + 2 * switch + 1, 50)).is_err());
    }

    /// A yield comes back to its return: a run that ends there cut its segment short, and a
    /// start straight after it is a way the analysis doesn't have.
    #[test]
    fn a_segment_goes_on_past_a_yield() {
        let c = crate::compile_source(
            "jobs_preempt.moon",
            include_str!("../../../tests/programs/jobs_preempt.moon"),
            crate::Options::default(),
        );
        let (start, yields) = (mark(&c, "LOW.start i13 (start)"), mark(&c, "LOW.start i13+1 (CHANG1 call)"));
        let piece = c.timing().unwrap().pieces[&(MarkId::new(start as usize), MarkId::new(yields as usize))].get();
        let measured = check(&c, &run(vec![at(start, 100, 0, 0), at(yields, 100 + piece, 0, 0)])).unwrap();
        assert!(measured.segments.is_empty());
        assert_eq!(measured.cut_short.values().copied().collect::<Vec<_>>(), [piece]);
        assert_eq!(
            check(&c, &run(vec![at(yields, 100, 0, 0), at(start, 110, 0, 0)])),
            Err("unknown piece LOW.start i13+1 (CHANG1 call) → LOW.start i13 (start) (measured 10)".to_string())
        );
        // A switch to another job takes at most `Timing::switch`, and isn't the segment's.
        let switch = c.timing().unwrap().switch.get();
        let other = |cycle| Mark {
            word: 2,
            ..at(start, cycle, 0, 0)
        };
        let marks = vec![
            at(start, 100, 0, 0),
            at(yields, 100 + piece, 0, 0),
            other(100 + piece + switch),
        ];
        let measured = check(&c, &run(marks)).unwrap();
        assert_eq!(measured.yields.values().copied().collect::<Vec<_>>(), [switch]);
        let marks = vec![at(yields, 100, 0, 0), other(101 + switch)];
        assert_eq!(
            check(&c, &run(marks)),
            Err(format!(
                "yield LOW.start i13+1 (CHANG1 call) → LOW.start i13 (start): measured {} > static {switch}",
                switch + 1
            ))
        );
    }

    #[test]
    fn counters_that_go_back_fail() {
        let c = compiled();
        let (start, exit) = (mark(&c, "main i0+4 (CHANG1 return)"), mark(&c, "$tests::exit_with"));
        assert_eq!(
            check(&c, &run(vec![at(start, 100, 0, 9), at(exit, 100 + PIECE, 0, 3)])),
            Err("yaAGC's interrupt count went back from 9 to 3 between two marks".to_string())
        );
        assert!(check(&c, &run(vec![at(start, 100, 0, 0), at(exit, 100 + PIECE, 0, 200)])).is_err());
    }

    #[test]
    fn a_restart_cuts_short_what_is_under_way_and_checking_goes_on_after_it() {
        let c = compiled();
        let (begin, exit) = (mark(&c, "main i0 (start)"), mark(&c, "$tests::exit_with"));
        let mut observation = run(vec![at(begin, 100, 0, 0), at(exit, 200 + PIECE, 0, 0)]);
        observation.restarts.push(Restart { cycle: 150, alarm: None });
        let measured = check(&c, &observation).unwrap();
        // Cut short by the restart: within its bound, but no measure.
        assert!(measured.segments.is_empty() && measured.pieces.is_empty());
        assert_eq!(measured.cut_short.values().copied().collect::<Vec<_>>(), [0]);
        assert!(measured.restart_only.is_empty());
        // After it, a piece is checked as before one.
        let (mut marks, back, _) = lead(&c, 200);
        marks.push(at(exit, back + PIECE + 1, 0, 0));
        let mut observation = run(marks);
        observation.restarts.push(Restart { cycle: 150, alarm: None });
        assert_eq!(
            check(&c, &observation),
            Err(format!(
                "piece main i0+4 (CHANG1 return) → $tests::exit_with i2+3 (EXIT call): measured {} > static {PIECE}",
                PIECE + 1
            ))
        );
    }

    #[test]
    fn a_start_reached_only_after_a_restart_is_listed() {
        let c = compiled();
        let start = mark(&c, "main i0 (start)");
        let mut observation = run(vec![at(start, 200, 0, 0)]);
        observation.restarts.push(Restart { cycle: 150, alarm: None });
        let measured = check(&c, &observation).unwrap();
        // The run ends inside it, after the restart: it is measured there, cut short.
        assert!(measured.segments.is_empty());
        assert_eq!(measured.cut_short.len(), 1);
        assert_eq!(measured.restart_only.len(), 1);
    }

    /// A goto's stretch: `INHINT`, `OWNWORD` (21), `SAVE` (47 and the code to `SWRETURN`),
    /// `SWRETURN` (37) to the entry's `OWNWORD` (21) and `RELINT`.
    const GOTO: &str = "
state main () {
    goto other(x: 3);
}

state other (x: int) {
    $tests::exit_with(value: x);
    done;
}
";

    /// Each mark of `GOTO`'s stretch in the order a run reaches them, with each piece's bound,
    /// and `other`'s start.
    fn stretch(c: &Compilation) -> Vec<(u32, u64)> {
        let names = [
            "main i0.bb0.checkpoint (INHINT, CHANG1 return)",
            "main i0.bb0.checkpoint+1 (OWNWORD call)",
            "main i0.bb0.checkpoint+2 (OWNWORD return)",
            "main i0.bb0.checkpoint+3 (SAVE call)",
            "main i0.bb0.save+4 (SWRETURN call)",
            "main i0.bb0.checkpoint+4 (OWNWORD call)",
            "main i0.bb0.checkpoint+5 (OWNWORD return, RELINT)",
            "other i1 (start)",
        ];
        let ids: Vec<u32> = names.iter().map(|n| mark(c, n)).collect();
        let pieces = &c.timing().unwrap().pieces;
        let mut out = vec![(ids[0], 0)];
        for w in ids.windows(2) {
            let key = (MarkId::new(w[0] as usize), MarkId::new(w[1] as usize));
            out.push((w[1], pieces[&key].get()));
        }
        out
    }

    /// A run through `stretch`, each piece at its bound, interrupts allowed outside the stretch,
    /// with `change` made to the `i`th mark.
    fn through(c: &Compilation, i: usize, change: impl Fn(Mark) -> Mark) -> Observation {
        let marks = stretch(c);
        let mut cycle = 100;
        let mut out = Vec::new();
        for (k, &(id, piece)) in marks.iter().enumerate() {
            cycle += piece;
            let mark = Mark {
                interrupts_allowed: k == 0 || k == marks.len() - 1,
                ..at(id, cycle, 0, 0)
            };
            out.push(if k == i { change(mark) } else { mark });
        }
        run(out)
    }

    fn goto(wcet_mutation: Option<compiler::analysis::wcet::Mutation>) -> Compilation {
        crate::compile_source(
            "main.moon",
            GOTO,
            crate::Options {
                poison: true,
                wcet_mutation,
                ..crate::Options::default()
            },
        )
    }

    #[test]
    fn a_stretch_is_timed_from_its_inhint_to_its_relint() {
        let c = goto(None);
        let marks = stretch(&c);
        let time: u64 = marks[1..marks.len() - 1].iter().map(|(_, p)| p).sum();
        let measured = check(&c, &through(&c, usize::MAX, |m| m)).unwrap();
        assert_eq!(measured.stretches.values().copied().collect::<Vec<_>>(), [time]);
        // With its calls free the bound is under the pieces' sum, which the stretch's time is.
        let free = goto(Some(compiler::analysis::wcet::Mutation::FreeInhibitedCalls));
        let err = check(&free, &through(&free, usize::MAX, |m| m)).unwrap_err();
        assert!(
            err.starts_with(&format!(
                "stretch from main i0.bb0.checkpoint (INHINT, CHANG1 return): measured {time} > static "
            )),
            "{err}"
        );
    }

    #[test]
    fn a_stretch_holds_interrupts_off_and_none_runs_in_it() {
        let c = goto(None);
        assert_eq!(
            check(
                &c,
                &through(&c, 2, |m| Mark {
                    interrupts_allowed: true,
                    ..m
                })
            ),
            Err(
                "stretch from main i0.bb0.checkpoint (INHINT, CHANG1 return): interrupts allowed at main \
                 i0.bb0.checkpoint+2 (OWNWORD return), after main i0.bb0.checkpoint+1 (OWNWORD call), \
                 before its RELINT"
                    .to_string()
            )
        );
        assert_eq!(
            check(&c, &through(&c, 3, |m| Mark { isr: 4, ..m })),
            Err(
                "stretch from main i0.bb0.checkpoint (INHINT, CHANG1 return): an interrupt ran inside it, before main \
                 i0.bb0.checkpoint+3 (SAVE call)"
                    .to_string()
            )
        );
        assert_eq!(
            check(&c, &through(&c, 3, |m| Mark { rupt: Some(5), ..m })),
            Err(
                "stretch from main i0.bb0.checkpoint (INHINT, CHANG1 return): another context ran at main \
                 i0.bb0.checkpoint+3 (SAVE call), after main i0.bb0.checkpoint+2 (OWNWORD return), before \
                 its RELINT"
                    .to_string()
            )
        );
    }
}

//! A run's marks against the compiler's bounds (proposal timing, 5.3–5.5): every interval
//! between two marks must take at most its piece's bound, and every segment at most its WCET.
//!
//! yaAGC logs each arrival at a mark ([`harness::Mark`]). The marks are cut into contexts: the
//! jobs, whose marks come outside interrupts, each logging `CURJOB`, and each interrupt's run. A
//! job's interval is its cycles less those counter increments stole and those interrupts took; an
//! interrupt's, less those stolen.
//!
//! - Two marks of the same job in a row are a piece, which must take at most its bound. One the
//!   analysis has no piece for fails, unless the first mark is a runtime call that may not come
//!   back (a sleep, a leave, an abort): the runtime ran after it, and nothing bounds that here.
//! - A yield that switches jobs runs from the yielding job's call to the next job's first mark:
//!   it must take at most what the yield costs to its own return, the dispatch included.
//! - A segment's measure is the sum of its job's intervals from its start to the next start, or
//!   until a mark nothing bounds. It must take at most the segment's WCET.
//!
//! Checking stops at the run's first restart. The runtime's code between marks is checked only as
//! a call's piece, from the call to its return.

use std::collections::{BTreeMap, HashMap};

use compiler::{
    Compilation,
    analysis::wcet::{MarkId, MarkKind, Segment, SegmentId, SegmentKind, Timing, WorstStep},
    interface::{Behaviour, interface},
};
use harness::{Mark, Observation};
use syntax::index::Idx;

/// The erasable word each mark logs: the job that ran it.
pub const MARK_WORD: &str = "CURJOB";

/// What a run measured, each the largest of its kind.
#[derive(Debug, Default, Clone, PartialEq, Eq)]
pub struct Measured {
    /// Each piece's time, by its marks.
    pub pieces: BTreeMap<(MarkId, MarkId), u64>,
    /// Each segment's measure, by the segment.
    pub segments: BTreeMap<SegmentId, u64>,
    /// Each yield that switched jobs, by its call's mark: from the call to the next job's first mark.
    pub yields: BTreeMap<MarkId, u64>,
}

/// A measure under way: from a segment's start, the time of its job's intervals so far.
struct Open {
    segment: SegmentId,
    bound: u64,
    sum: u64,
}

struct Checker<'a> {
    c: &'a Compilation,
    timing: &'a Timing,
    /// The segments that start at each mark: the worst one bounds the measure.
    starts: HashMap<MarkId, SegmentId>,
    open: HashMap<Context, Open>,
    measured: Measured,
}

/// A run's context: a job, by its `CURJOB`, or an interrupt, by its number.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum Context {
    Job(u16),
    Interrupt(u8),
}

/// Checks `observation`'s marks against `c`'s bounds, and says what it measured, or the first
/// interval or measure over its bound.
pub fn check(c: &Compilation, observation: &Observation) -> Result<Measured, String> {
    let Some(timing) = c.timing() else {
        return Ok(Measured::default());
    };
    let mut starts: HashMap<MarkId, SegmentId> = HashMap::new();
    let mark_at: HashMap<_, _> = timing.marks.iter_enumerated().map(|(id, m)| (m.at, id)).collect();
    for (id, s) in timing.segments.iter_enumerated() {
        if s.kind == SegmentKind::Sub {
            continue;
        }
        let Some(&mark) = mark_at.get(&s.start) else { continue };
        match starts.get(&mark) {
            Some(&other) if from_start(&timing.segments[other]) >= from_start(s) => {}
            _ => {
                starts.insert(mark, id);
            }
        }
    }
    let mut checker = Checker {
        c,
        timing,
        starts,
        open: HashMap::new(),
        measured: Measured::default(),
    };
    let end = observation.restarts.first().map_or(u64::MAX, |r| r.cycle);
    let mut job: Option<&Mark> = None;
    let mut interrupt: HashMap<u8, &Mark> = HashMap::new();
    for mark in observation.marks.iter().take_while(|m| m.cycle < end) {
        let id = checker.id(mark)?;
        match mark.rupt {
            None => {
                let at = Context::Job(mark.word);
                if let Some(last) = job {
                    let time = (mark.cycle - last.cycle) - (mark.stolen - last.stolen) - (mark.isr - last.isr);
                    let from = Context::Job(last.word);
                    checker.interval(from, checker.id(last)?, at, id, time)?;
                }
                checker.arrive(at, id)?;
                job = Some(mark);
            }
            Some(rupt) => {
                let at = Context::Interrupt(rupt);
                // An interrupt's run is the marks with its `isr`, which only its `RESUME` moves.
                match interrupt.get(&rupt) {
                    Some(last) if last.isr == mark.isr => {
                        let time = (mark.cycle - last.cycle) - (mark.stolen - last.stolen);
                        checker.interval(at, checker.id(last)?, at, id, time)?;
                    }
                    _ => checker.close(at)?,
                }
                checker.arrive(at, id)?;
                interrupt.insert(rupt, mark);
            }
        }
    }
    let open: Vec<Context> = checker.open.keys().copied().collect();
    for context in open {
        checker.close(context)?;
    }
    Ok(checker.measured)
}

impl Checker<'_> {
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

    /// The interval from mark `a` in context `from` to mark `b` in `to`, which took `time`.
    fn interval(&mut self, from: Context, a: MarkId, to: Context, b: MarkId, time: u64) -> Result<(), String> {
        let name = |id| self.c.mark_name(id);
        if from == to {
            if let Some(&bound) = self.timing.pieces.get(&(a, b)) {
                let bound = bound.get();
                if time > bound {
                    return Err(format!("piece {} → {}: measured {time} > static {bound}", name(a), name(b)));
                }
                let most = self.measured.pieces.entry((a, b)).or_default();
                *most = (*most).max(time);
                if let Some(open) = self.open.get_mut(&from) {
                    open.sum += time;
                }
                return Ok(());
            }
            if self.may_not_return(a) {
                return self.close(from);
            }
            return Err(format!("unknown piece {} → {} (measured {time})", name(a), name(b)));
        }
        // Another job's mark: a yield that switched, or the last job left.
        let Some(bound) = yield_bound(self.timing, a) else {
            return self.close(from);
        };
        let most = self.measured.yields.entry(a).or_default();
        *most = (*most).max(time);
        if time > bound {
            return Err(format!("yield {} → {}: measured {time} > static {bound}", name(a), name(b)));
        }
        if let Some(open) = self.open.get_mut(&from) {
            open.sum += time;
        }
        Ok(())
    }

    /// Whether mark `a` is a runtime call that may not come back to the code after it.
    fn may_not_return(&self, a: MarkId) -> bool {
        self.kinds(a).iter().any(|k| match k {
            MarkKind::Call(s) => interface()
                .call(*s)
                .is_none_or(|c| !matches!(c.behaviour, Behaviour::Returns(_))),
            _ => false,
        })
    }

    /// Arriving at mark `id` in `context`: a segment's start ends the measure before it and opens
    /// its own.
    fn arrive(&mut self, context: Context, id: MarkId) -> Result<(), String> {
        let Some(&segment) = self.starts.get(&id) else {
            return Ok(());
        };
        self.close(context)?;
        let bound = from_start(&self.timing.segments[segment]);
        self.open.insert(context, Open { segment, bound, sum: 0 });
        Ok(())
    }

    fn close(&mut self, context: Context) -> Result<(), String> {
        let Some(open) = self.open.remove(&context) else {
            return Ok(());
        };
        if open.sum > open.bound {
            return Err(format!(
                "segment {}: measured {} > static {}",
                self.c.segment_name(open.segment),
                open.sum,
                open.bound
            ));
        }
        let most = self.measured.segments.entry(open.segment).or_default();
        *most = (*most).max(open.sum);
        Ok(())
    }
}

/// Segment `s`'s bound from its start mark: its WCET, less the dispatch into it, which runs before.
fn from_start(s: &Segment) -> u64 {
    match s.worst.first() {
        Some(WorstStep::Dispatch(dispatch)) => s.wcet.get() - dispatch.get(),
        _ => s.wcet.get(),
    }
}

/// If mark `a` is a yield's call, the most from it to its return: what the yield costs, the
/// dispatch back included, which bounds the time to the next job's first mark too.
fn yield_bound(timing: &Timing, a: MarkId) -> Option<u64> {
    let kinds = |id: MarkId| &timing.marks[id].kinds;
    let s = kinds(a).iter().find_map(|k| match k {
        MarkKind::Call(s)
            if interface()
                .call(*s)
                .is_some_and(|c| matches!(c.behaviour, Behaviour::Yields(_))) =>
        {
            Some(*s)
        }
        _ => None,
    })?;
    timing
        .pieces
        .iter()
        .filter(|((p, q), _)| *p == a && kinds(*q).contains(&MarkKind::Return(s)))
        .map(|(_, mct)| mct.get())
        .max()
}

/// The coverage file of one run (proposal timing, 5.5): each segment, piece and switching yield
/// with its bound and the most it measured, `null` where the run never reached it.
#[must_use]
pub fn coverage(c: &Compilation, run: &str, measured: &Measured) -> String {
    let Some(timing) = c.timing() else {
        return format!(
            "{{\"run\": {}, \"segments\": [], \"pieces\": [], \"yields\": []}}\n",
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
                "    {{\"segment\": {}, \"static\": {}, \"measured\": {}}}",
                json(&c.segment_name(id)),
                s.wcet.get(),
                most(measured.segments.get(&id))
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
            let bound = yield_bound(timing, a)?;
            Some(format!(
                "    {{\"yield\": {}, \"static\": {bound}, \"measured\": {}}}",
                json(&c.mark_name(a)),
                most(measured.yields.get(&a))
            ))
        })
        .collect();
    format!(
        "{{\n  \"run\": {},\n  \"segments\": [\n{}\n  ],\n  \"pieces\": [\n{}\n  ],\n  \"yields\": [\n{}\n  ]\n}}\n",
        json(run),
        segments.join(",\n"),
        pieces.join(",\n"),
        yields.join(",\n")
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

    /// `main`'s entry to `exit_with`'s `TC EXIT` is one piece: `CAF; TS; TC` 5, `test`'s `EXTEND
    /// QXCH; CAF; TS; CAF; XCH; EXTEND QXCH; RETURN` 16, `CAE; XCH; CAE; XCH; TC` 9 and
    /// `exit_with`'s `EXTEND QXCH; CAE; XCH` 7.
    const PROGRAM: &str = "
state main () {
    $tests::exit_with(value: test());
    done;
}

sub test() -> int {
    return 5678;
}
";
    const PIECE: u64 = 37;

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

    #[test]
    fn a_piece_at_its_bound_passes_and_one_over_fails() {
        let c = compiled();
        let (start, exit) = (mark(&c, "main i0 (start)"), mark(&c, "$tests::exit_with"));
        let measured = check(&c, &run(vec![at(start, 100, 0, 0), at(exit, 100 + PIECE, 0, 0)])).unwrap();
        let key = (MarkId::new(start as usize), MarkId::new(exit as usize));
        assert_eq!(measured.pieces.get(&key), Some(&PIECE));
        assert_eq!(c.timing().unwrap().pieces[&key].get(), PIECE);
        assert_eq!(measured.segments.values().copied().collect::<Vec<_>>(), [PIECE]);
        assert_eq!(
            check(&c, &run(vec![at(start, 100, 0, 0), at(exit, 101 + PIECE, 0, 0)])),
            Err(format!(
                "piece main i0 (start) → $tests::exit_with i2+3 (EXIT call): measured {} > static {PIECE}",
                PIECE + 1
            ))
        );
    }

    #[test]
    fn what_counters_and_interrupts_took_is_not_the_piece_s() {
        let c = compiled();
        let (start, exit) = (mark(&c, "main i0 (start)"), mark(&c, "$tests::exit_with"));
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
    fn marks_after_a_restart_are_not_checked() {
        let c = compiled();
        let (start, exit) = (mark(&c, "main i0 (start)"), mark(&c, "$tests::exit_with"));
        let mut observation = run(vec![at(start, 100, 0, 0), at(exit, 200 + PIECE, 0, 0)]);
        observation.restarts.push(Restart { cycle: 150, alarm: None });
        assert!(check(&c, &observation).is_ok());
    }
}

//! `@budget` (E1002): each segment of a state, in every job's copy, and each run of a sub or a
//! task fits the budget its state or sub declares. A segment's WCET includes the runtime's calls
//! at this program's sizes, so a budget that held can break when a job or task is added: the
//! error lists those calls.

use std::collections::BTreeMap;

use syntax::{Code, Diagnostic, Diagnostics, SourceMap};

use crate::{
    analysis::wcet::{SegmentKind, Timing, WorstStep},
    hir::{FnId, Hir},
    lir::Lir,
    mir::Mir,
    report::how_text,
    symbol::Interner,
};

/// Reports each state or sub with a segment over its budget, once, at its worst segment.
pub fn check(
    hir: &Hir,
    mir: &Mir,
    lir: &Lir,
    timing: &Timing,
    sources: &SourceMap,
    interner: &Interner,
    diagnostics: &mut Diagnostics,
) {
    // Each function over budget: its segments over it, worst first.
    let mut over: BTreeMap<FnId, Vec<usize>> = BTreeMap::new();
    for (i, segment) in timing.segments.iter().enumerate() {
        let instance = &lir.instances[segment.start.instance];
        let Some(f) = mir.bodies[instance.body].origin else { continue };
        let Some(budget) = hir.fns[f].budget else { continue };
        if segment.wcet.get() * 3 > budget.thirds {
            over.entry(f).or_default().push(i);
        }
    }
    let segments: Vec<_> = timing.segments.iter().collect();
    for (f, mut list) in over {
        let budget = hir.fns[f].budget.expect("over a budget it has");
        list.sort_by_key(|&i| std::cmp::Reverse(segments[i].wcet));
        let worst = segments[list[0]];
        let body = interner.get(lir.instances[worst.start.instance].name);
        let what = match worst.kind {
            SegmentKind::State { job, how } => {
                let job = lir.jobs.iter().find(|j| j.row == job).map_or("?", |j| interner.get(j.name));
                format!("job {job}'s state {}, {}", interner.get(hir.fns[f].name), how_text(how))
            }
            SegmentKind::Task(row) => {
                let task = lir.tasks.iter().find(|t| t.row == row).map_or("?", |t| interner.get(t.name));
                format!("task {task}'s run")
            }
            SegmentKind::Sub => format!("sub {body}"),
        };
        let wcet = worst.wcet.get() * 3;
        let written = sources.text(budget.value);
        let mut d = Diagnostic::error(
            Code::OverBudget,
            format!(
                "{what}: WCET {}, over its budget of {} by {}",
                thirds(wcet),
                in_mct(written, budget.thirds),
                thirds(wcet - budget.thirds),
            ),
            hir.fns[f].span,
            format!("WCET {}", thirds(wcet)),
        )
        .with_secondary(budget.span, "its budget");
        if list.len() > 1 {
            d = d.with_note(format!("{} more of its segments are over it", list.len() - 1));
        }
        let mut calls = BTreeMap::new();
        runtime_calls(&worst.worst, 1, &mut calls);
        if !calls.is_empty() {
            let listed: Vec<String> = calls
                .iter()
                .map(|(name, &(each, times))| match times {
                    1 => format!("{name} {each} mct"),
                    _ => format!("{name} {each} mct ×{times}"),
                })
                .collect();
            d = d.with_note(format!(
                "its worst path calls the runtime, at this program's sizes: {}",
                listed.join(", ")
            ));
        }
        diagnostics.emit(d.with_help("make the code shorter, split it at a yield, or raise the budget"));
    }
}

/// `n` thirds of an MCT, as `853⅓ mct`.
fn thirds(n: u64) -> String {
    let fraction = match n % 3 {
        0 => "",
        1 => "⅓",
        _ => "⅔",
    };
    format!("{}{fraction} mct", n / 3)
}

/// `10ms (853⅓ mct)`, or `150mct` as it is.
fn in_mct(written: &str, n: u64) -> String {
    if n % 3 == 0 && written == format!("{}mct", n / 3) {
        written.to_string()
    } else {
        format!("{written} ({})", thirds(n))
    }
}

/// Each runtime call on `steps`, `times` times over, by name: what one costs, and how many.
fn runtime_calls(steps: &[WorstStep], times: u64, calls: &mut BTreeMap<String, (u64, u64)>) {
    for step in steps {
        match step {
            WorstStep::Code(_) => {}
            WorstStep::Call(name, mct) => add(calls, &name.to_string(), mct.get(), times),
            WorstStep::Dispatch(mct) => add(calls, "dispatch", mct.get(), times),
            WorstStep::Loop { back_edges, round, .. } => {
                runtime_calls(round, times * u64::from(*back_edges), calls);
            }
        }
    }
}

/// One more `times` calls to `name`, which costs `each`: the dearest, if they differ.
fn add(calls: &mut BTreeMap<String, (u64, u64)>, name: &str, each: u64, times: u64) {
    let entry = calls.entry(name.to_string()).or_insert((each, 0));
    entry.0 = entry.0.max(each);
    entry.1 += times;
}

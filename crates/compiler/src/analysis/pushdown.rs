//! The push-down depth check (docs/proposals/vectors-and-maths.md 7.2): every interpretive
//! region keeps what it pushes within the 34 words of the job's work area the interpreter leaves
//! to the push-down list, or the program is refused (E0923).
//!
//! The interpreter never checks the depth itself (INTERPRETER.agc PUSH, 2424ff): a push past
//! word 33 writes over LVSQUARE, LV, X1, X2, S1, S2 and QPRET (34D-42D), with no alarm.
//!
//! The bound is the simplest sound one: walk each region's ops in order, as PUSHLOC moves, and
//! take the most words on the list at once. Each region must give back all it pushed by its
//! `EXIT`, so every region starts on an empty list: a job's area is emptied at its start and at
//! a restart (`JOBVAC`), and a job switch keeps it. There are no calls inside a region, so no
//! depths add across one. A region that doesn't balance, or pops what it never pushed, is a
//! compiler bug.
//!
//! [`step`] says what each op does to the list. It matches every [`Interpretive`] op, so a new
//! op doesn't compile until it says.

use syntax::{Code, Diagnostic, Diagnostics, Span};

use crate::lir::{InstanceId, Interpretive, Item, Lir};

/// The words of a job's work area a push-down chain may use: 0D to 33D. The interpreter keeps
/// its own registers in 34D to 42D (luminary-notes.md, ERASABLE_ASSIGNMENTS.agc:151-158).
pub const LIMIT: u32 = 34;

/// What MPAC holds, which says how many words a push takes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Mode {
    /// A `dp`: a push takes 2 words.
    Double,
    /// A triple-precision value: 3 words.
    Triple,
    /// A vector of three `dp`s: 6 words.
    Vector,
}

impl Mode {
    /// The words a push of MPAC in this mode takes (INTERP:232-262).
    #[must_use]
    pub fn words(self) -> u32 {
        match self {
            Mode::Double => 2,
            Mode::Triple => 3,
            Mode::Vector => 6,
        }
    }
}

/// What one op does to the push-down list.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Step {
    /// Neither pushes nor pops.
    Keep,
    /// Pushes this many words.
    Push(u32),
    /// Pops this many words: an op whose operand address is omitted.
    Pop(u32),
}

/// What `op` does to the list with MPAC in `mode`, and the mode after it.
#[must_use]
pub fn step(op: &Interpretive, mode: Option<Mode>) -> (Step, Option<Mode>) {
    match op {
        // Each takes its operand by address.
        Interpretive::Dload(_) | Interpretive::Dmp(_) | Interpretive::Ddv(_) | Interpretive::Dot(_) => {
            (Step::Keep, Some(Mode::Double))
        }
        Interpretive::Vload(_)
        | Interpretive::Vxv(_)
        | Interpretive::Mxv(_)
        | Interpretive::Vxm(_)
        | Interpretive::Vad(_)
        | Interpretive::Vsu(_)
        | Interpretive::Vxsc(_) => (Step::Keep, Some(Mode::Vector)),
        Interpretive::Store(_) | Interpretive::Vstore(_) | Interpretive::Rtb(_) => (Step::Keep, mode),
        // A unary op: it works on MPAC, and takes no address to omit.
        Interpretive::Abval => (Step::Keep, Some(Mode::Double)),
        Interpretive::Unit => (Step::Keep, Some(Mode::Vector)),
    }
}

/// The most words a sequence of steps has on the list at once, from an empty list.
///
/// # Panics
///
/// If the steps pop more than they pushed, or end with words still on the list: the compiler
/// made a region that doesn't balance.
#[must_use]
pub fn deepest(steps: impl IntoIterator<Item = Step>) -> u32 {
    let (mut depth, mut deepest) = (0u32, 0u32);
    for s in steps {
        match s {
            Step::Keep => {}
            Step::Push(words) => {
                depth += words;
                deepest = deepest.max(depth);
            }
            Step::Pop(words) => {
                depth = depth
                    .checked_sub(words)
                    .unwrap_or_else(|| panic!("compiler bug: an interpretive region pops {words} words with {depth} pushed"));
            }
        }
    }
    assert!(
        depth == 0,
        "compiler bug: an interpretive region ends with {depth} words pushed"
    );
    deepest
}

/// The most words `ops` have on the push-down list at once.
#[must_use]
pub fn region_depth(ops: &[Interpretive]) -> u32 {
    let mut mode = None;
    deepest(ops.iter().map(|op| {
        let (s, after) = step(op, mode);
        mode = after;
        s
    }))
}

/// One interpretive region of the program and how deep it pushes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RegionDepth {
    /// The body whose code it is in.
    pub instance: InstanceId,
    /// The source of its `TC INTPRET`: the expression it computes.
    pub span: Span,
    /// The most words on the list at once.
    pub deepest: u32,
}

/// Every interpretive region in the program, in instance and code order.
#[must_use]
pub fn regions(lir: &Lir) -> Vec<RegionDepth> {
    let mut out = Vec::new();
    for (instance, body) in lir.instances.iter_enumerated() {
        let mut span = body.span;
        for item in &body.items {
            match item {
                Item::Insn { span: at, .. } => span = *at,
                Item::Interp(region) => out.push(RegionDepth {
                    instance,
                    span,
                    deepest: region_depth(&region.ops),
                }),
                _ => {}
            }
        }
    }
    out
}

/// E0923 for a region deeper than [`LIMIT`], or nothing.
#[must_use]
pub fn diagnostic(region: &RegionDepth) -> Option<Diagnostic> {
    (region.deepest > LIMIT).then(|| {
        Diagnostic::error(
            Code::PushDownTooDeep,
            format!(
                "this expression needs {} words of push-down; {LIMIT} fit in the job's interpreter area",
                region.deepest
            ),
            region.span,
            format!("{} words deep", region.deepest),
        )
        .with_note("the interpreter keeps its own registers in the area's words past 33D, and a deeper push would overwrite them")
        .with_help("split a subexpression out with a `let` above")
    })
}

/// Refuses each region deeper than [`LIMIT`] (E0923). Returns whether any was.
pub fn check(regions: &[RegionDepth], diagnostics: &mut Diagnostics) -> bool {
    let mut refused = false;
    for region in regions {
        if let Some(d) = diagnostic(region) {
            diagnostics.emit(d);
            refused = true;
        }
    }
    refused
}

#[cfg(test)]
mod tests {
    use super::*;

    fn pushes(words: &[u32]) -> Vec<Step> {
        let mut steps: Vec<Step> = words.iter().map(|&w| Step::Push(w)).collect();
        steps.extend(words.iter().rev().map(|&w| Step::Pop(w)));
        steps
    }

    #[test]
    fn the_deepest_is_the_most_words_pushed_at_once() {
        assert_eq!(deepest([]), 0);
        assert_eq!(deepest([Step::Keep, Step::Keep]), 0);
        // 5d 7.2's example: two crosses of crosses, each 6 deep, the second while the first's
        // 6 words wait.
        let cross = [Step::Push(6), Step::Keep, Step::Pop(6)];
        let mut steps = cross.to_vec();
        steps.push(Step::Push(6));
        steps.extend(cross);
        steps.push(Step::Pop(6));
        assert_eq!(deepest(steps), 12);
        // Pushed and popped again, the list is reused.
        assert_eq!(deepest(pushes(&[6, 6]).into_iter().chain(pushes(&[2, 3]))), 12);
    }

    #[test]
    fn widths_follow_the_mode() {
        assert_eq!([Mode::Double, Mode::Triple, Mode::Vector].map(Mode::words), [2, 3, 6]);
    }

    #[test]
    fn exactly_the_limit_fits_and_past_it_is_refused() {
        use syntax::index::Idx;
        let at = |deepest| RegionDepth {
            instance: InstanceId::new(0),
            span: Span::new(syntax::FileId::new(0), 0, 0),
            deepest,
        };
        // 17 dp pushes, and 5 vectors and 2 dps, are exactly 34 words.
        assert_eq!(deepest(pushes(&[2; 17])), LIMIT);
        assert_eq!(deepest(pushes(&[6, 6, 6, 6, 6, 2, 2])), LIMIT);
        assert!(diagnostic(&at(deepest(pushes(&[2; 17])))).is_none());
        // 18 dp pushes, and 6 vectors, are past it.
        assert_eq!(deepest(pushes(&[2; 18])), 36);
        assert!(diagnostic(&at(deepest(pushes(&[6; 6])))).is_some());
        assert!(diagnostic(&at(LIMIT + 1)).is_some());
        let mut diagnostics = Diagnostics::new();
        assert!(!check(&[at(0), at(LIMIT)], &mut diagnostics));
        assert!(check(&[at(LIMIT), at(36)], &mut diagnostics));
        assert_eq!(diagnostics.error_count(), 1);
    }

    #[test]
    #[should_panic(expected = "ends with 2 words pushed")]
    fn a_region_that_leaves_words_pushed_is_a_compiler_bug() {
        let _ = deepest([Step::Push(2)]);
    }

    #[test]
    #[should_panic(expected = "pops 6 words with 2 pushed")]
    fn a_region_that_pops_what_it_never_pushed_is_a_compiler_bug() {
        let _ = deepest([Step::Push(2), Step::Pop(6)]);
    }
}

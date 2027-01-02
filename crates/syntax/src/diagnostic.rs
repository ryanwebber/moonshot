//! Diagnostics, and the renderer that prints them with the source line and carets.

use std::fmt::Write;

use crate::source::{SourceMap, Span};

/// Defines `Code`, with each variant's stable text and `Code::ALL`.
macro_rules! codes {
    ($($(#[$doc:meta])* $name:ident = $text:literal,)*) => {
        /// A stable error code, such as `E0201`. `docs/diagnostics.md` lists each one with its
        /// rule and the test that covers it, and a test in the `moonshot` crate checks both.
        #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
        pub enum Code {
            $($(#[$doc])* $name,)*
        }

        impl Code {
            /// Every code, in numeric order.
            pub const ALL: &[Code] = &[$(Code::$name,)*];

            pub fn as_str(self) -> &'static str {
                match self {
                    $(Code::$name => $text,)*
                }
            }
        }
    };
}

codes! {
    // The front end.
    /// A character that isn't part of any token.
    InvalidCharacter = "E0001",
    /// A syntax error.
    Syntax = "E0002",
    /// A syntax form that parses but has no meaning yet.
    Unsupported = "E0004",
    /// A number literal with more digits than any value needs.
    NumberTooLong = "E0005",
    /// A `0o` number with a digit that isn't octal, or none.
    BadOctal = "E0006",

    // Names and types.
    DuplicateDefinition = "E0101",
    NoMain = "E0102",
    UnknownType = "E0103",
    UnknownName = "E0104",
    UnknownSub = "E0105",
    UnknownModule = "E0106",
    DuplicateParameter = "E0107",
    CallToState = "E0108",
    /// `main` isn't a state with no parameters.
    BadMain = "E0109",
    /// An expression whose type isn't the one its place needs.
    TypeMismatch = "E0110",
    /// An assignment to something that isn't a `var`.
    AssignToImmutable = "E0111",
    /// A value whose type is a number its place's type doesn't hold, so it needs an `as`.
    NoImplicitConversion = "E0112",
    /// A fraction with no numeric type around it to say its scale.
    UntypedLiteral = "E0113",
    /// An `as` that can't convert: a `bool` on either side.
    BadCast = "E0114",
    /// A type with the wrong type arguments, such as `sp` without a scale.
    BadTypeArgument = "E0115",
    /// A scale beyond what any number needs, written or computed.
    ScaleOutOfRange = "E0116",
    /// A unit that isn't made of the named units (semantics 2.2), or is written wrong.
    UnknownUnit = "E0117",
    /// Two units that must be the same and aren't: under `+`, `-` or a comparison, or a value and
    /// its place.
    UnitMismatch = "E0118",
    /// An `as` between units of different dimensions, such as a length to a speed.
    BadUnitConversion = "E0119",
    /// A `type` item named like a built-in type.
    BuiltinTypeName = "E0120",
    /// A type defined in terms of itself.
    RecursiveType = "E0121",
    /// `Enum::Name` where the enum has no such variant, or the type isn't an enum.
    UnknownVariant = "E0122",
    /// An `enum` with two variants of one name.
    DuplicateVariant = "E0123",
    /// A `const` whose value names itself, directly or through others.
    RecursiveConst = "E0124",
    /// A `const` whose value isn't a literal, another `const`, or minus either.
    BadConstValue = "E0125",
    /// A record type with two fields of one name.
    DuplicateField = "E0126",
    /// `r.f` or `R { f: … }` where the record has no field `f`.
    UnknownField = "E0127",
    /// A record literal that leaves a field out.
    MissingField = "E0128",
    /// A record literal that gives a field twice.
    FieldGivenTwice = "E0129",
    /// A field of something that isn't a record, or a record literal of a type that isn't one.
    NotARecord = "E0130",
    /// An assignment to something that isn't a variable or a field of one.
    BadAssignTarget = "E0131",
    /// A `None` whose place doesn't say what it's an `Option` of.
    UntypedNone = "E0132",
    /// A `vec` index that isn't a constant 0, 1 or 2.
    BadVecIndex = "E0133",
    /// An index on something that isn't a `vec`.
    NotAVec = "E0134",
    /// A vector literal without exactly three components.
    VecLength = "E0135",
    /// A `var`, local, parameter or return value longer than the compiler addresses.
    ValueTooLong = "E0136",
    /// A program defines some of the DSKY job's `noun`, `load`, `verb` and `change_program`, but not
    /// all four, or one not as the job calls it.
    BadDskyHook = "E0137",
    /// An `as` between units of one dimension whose factor no `sp` holds, even rounded.
    ConversionFactorRange = "E0140",
    /// A `pad var` whose type not every word the ground loads is a value of.
    PadType = "E0141",
    /// A `downlist` slot filled by a place whose words aren't the slot's.
    DownlistWords = "E0142",
    /// A `downlist` slot filled twice.
    DownlistTwice = "E0143",
    /// A `downlist` entry naming a slot the runtime's list doesn't have.
    UnknownDownlistSlot = "E0144",

    // Calls and returns.
    UnknownArgument = "E0201",
    DuplicateArgument = "E0202",
    MissingArgument = "E0203",
    NoValue = "E0204",
    UnexpectedReturnValue = "E0205",
    MissingReturnValue = "E0206",
    MissingReturn = "E0207",
    LiteralOutOfRange = "E0208",
    /// A literal its type can't hold exactly, written without a `~` to accept the rounding.
    InexactLiteral = "E0209",

    // `@asm`.
    UnknownInstruction = "E0301",
    AsmOperand = "E0302",
    /// `@asm` names a symbol the runtime doesn't define, or `FBANK`, which only the compiler writes.
    UnknownRuntimeSymbol = "E0303",
    /// An `@asm` declaration that isn't `effect: repeatable` or `effect: once`, or one given twice.
    AsmDeclaration = "E0304",
    /// An `@asm` `TS` that may overflow, or a `CCS`, whose skip doesn't land on an instruction.
    AsmSkip = "E0305",
    /// WCET can't bound the code an `@asm` is in: a call into the runtime whose way on
    /// isn't the one the interface declares, say.
    AsmUnbounded = "E0306",
    /// The overlay verifier can't follow the code an `@asm` is in: a `TC SAVE` with no `CAF`
    /// of what it saves before it, say.
    AsmUnchecked = "E0307",
    /// The code an `@asm` is in runs past the TC Trap's window with no instruction that sets its
    /// flag, or with only such instructions.
    AsmTcTrap = "E0308",

    // The analyses, and `once` and `commit`.
    // E0402-E0404 were an earlier once rule.
    Recursion = "E0401",
    /// A `once` call, or a plain `@asm`, without `commit` (semantics 6.4).
    CommitMissing = "E0410",
    /// A sub that commits an action but isn't declared `once`.
    CommitInRepeatableSub = "E0411",
    /// Something that can fail between a committed action and the state's `goto` or `done`.
    CouldFireTwice = "E0412",
    /// A word in a sub's effects list that isn't an effect, or one written twice.
    BadEffect = "E0413",

    // Exits, `then` and arms (proposal state-exits, sections 3-6).
    /// A `goto` into a state with exits that has no `then`, or a `then` where the target has none.
    ThenMissing = "E0420",
    /// `then` arms that miss an exit, handle one twice, name one the target doesn't have, or
    /// bind the wrong number of its values.
    ArmsNotExhaustive = "E0421",
    /// `exit` in a state that doesn't declare that exit, or an exit declared twice.
    UndeclaredExit = "E0422",
    /// A path through an arm that doesn't end in `goto`, `done`, `abort` or `restart`.
    ArmFallsOff = "E0423",
    /// `commit`, or a `once` action, in an arm.
    CommitInArm = "E0424",
    /// A cycle of `goto … then`: a state called with `then` from inside itself.
    ThenCycle = "E0425",
    /// `then goto X(…);` where the target hasn't exactly one exit, with no values.
    ShortThen = "E0426",

    // Control flow.
    /// `return` in a state.
    ReturnInState = "E0501",
    /// `done` in a sub.
    DoneInSub = "E0502",
    /// A state with a path that reaches its end without `done`.
    MissingDone = "E0503",
    /// A loop bound or range end that isn't a constant.
    NotConstant = "E0504",
    /// A `for` range whose start is past its end.
    EmptyRange = "E0505",
    /// A `while` bound below 1.
    BadBound = "E0506",

    // Checks.
    /// `saturate` or `wrap` around an expression whose outermost operation it doesn't apply to.
    NothingToHandle = "E0601",
    /// An `alarm` or `check` code that isn't a whole number written out, or one a program can't
    /// raise: zero, beyond 14 bits, or in a block the compiler's checks or the runtime use.
    BadAlarmCode = "E0602",
    /// `clamp(x, lo: a, hi: b)` with constant ends and `a` greater than `b`.
    EmptyClamp = "E0603",

    // `match`.
    /// A `match` with a value no arm matches.
    NonExhaustiveMatch = "E0701",
    /// A `match` arm no value reaches, because the arms above match all it would.
    UnreachableArm = "E0702",
    /// A pattern that can't match a value of the scrutinee's type.
    BadPattern = "E0703",

    // States and restarts.
    // E0801-E0803, E0806 and E0807 were state values and `yield`.
    /// `goto` in a sub.
    GotoInSub = "E0804",
    /// `goto` to something that isn't a state.
    GotoNotAState = "E0805",
    /// `goto S(a: x, ..)` to a state other than the one it's in.
    GotoRestOtherState = "E0808",
    // E0809 was a word and a value after `goto S(…)`.
    /// A state's `requires` that commits or calls a `once` sub: it runs at every `goto` into the
    /// state, so it must be repeatable.
    RequiresNotRepeatable = "E0810",
    /// A `goto` with no `else` into a state whose `requires` the compiler can't prove holds.
    RequiresUnproven = "E0811",
    /// A `goto … else` whose `else` block can reach its end instead of leaving the state.
    GotoElseFallsThrough = "E0812",
    /// A `goto … else` into a state with no `requires`.
    GotoElseNoRequires = "E0813",
    /// A `requires` written without its braces, `requires a`, or a second `requires` or `exits`
    /// clause: a state has one of each, `requires { a, b }`.
    RequiresClause = "E0814",
    // E0815 and E0816 were `goto … after d` and `goto … at t`.
    /// A job with more restart points than its resume table holds in its one bank: 511.
    TooManyRestartPoints = "E0817",
    /// A program whose workspaces, with the jobs' and the test words, take more unswitched
    /// erasable than the runtime leaves it.
    ErasableFull = "E0818",
    /// A program whose code doesn't fit in fixed memory: a part bigger than a bank, more parts
    /// than the banks hold, or more tables than bank 03 has room for.
    FixedFull = "E0819",

    // Jobs and tasks (proposal jobs-and-scheduler, 2.2, 2.4 and 2.6).
    /// An item in a job's block that isn't a state or a sub, one in a task's that isn't a sub, or
    /// a state or sub there that takes a module-level name.
    BlockItem = "E0901",
    /// A job without a `state start ()` in its block: one with no parameters, `requires` or
    /// `exits`.
    JobStart = "E0902",
    /// A `Job` or `Task` handle somewhere only a constant, a `let`, a parameter or an argument may
    /// hold one: a `var`, a record field, an `Option`'s payload, or a comparison.
    Handle = "E0903",
    /// A start and a stop of the same job, with constant operands, on a path to the same save.
    StartAndStop = "E0904",
    /// A module-level `var` that two roots write, or an output two roots of one program command:
    /// each has one writer.
    TwoWriters = "E0905",
    /// A task without a good `sub run()` in its block: one with no parameters, no return, not
    /// `once`, and called by nothing but T3RUPT.
    TaskRun = "E0906",
    /// A task with `on_error: OnError::Restart`: a task aborts or goes on.
    TaskRestart = "E0907",
    /// A `$task::schedule_at` of a constant task with `every`: the scheduler re-arms a periodic
    /// task itself.
    ScheduleAtPeriodic = "E0908",
    /// An `@asm RELINT` that interrupt code reaches: interrupts don't nest.
    RelintInInterrupt = "E0909",
    /// A disarm after an arm of the same task, on a path to the same save: the save would apply
    /// the arm.
    ArmAndDisarm = "E0910",

    // Programs (proposal jobs-and-scheduler, 2.2 and 2.4).
    /// A program without a `number`, or with one another program has.
    ProgramNumber = "E0911",
    /// A name in a program's block that isn't a job or task in its module, or one listed twice.
    ProgramRoot = "E0912",
    /// A program's `abort` that is the program itself or lists one of its roots.
    ProgramAbort = "E0913",
    /// More programs than the runtime's membership masks hold.
    TooManyPrograms = "E0914",
    /// A job in an abort program that doesn't outrank every job in no abort program.
    AbortPriority = "E0915",
    /// Code in an abort program's job that may not be there: a wait, an action (a `once` call or
    /// a plain `@asm`), or a check that can fail.
    AbortCode = "E0916",
    /// An output commanded by a root no program lists: no abort program would make it safe.
    OutputOutsidePrograms = "E0917",
    /// A start or arm of a root that the selected program never lists while its caller runs.
    AlwaysRefused = "E0918",
    /// A module-level `var` over two words that a task stores to: a job's read of it could tear.
    TaskVarTooLong = "E0919",
    /// More jobs started than the scheduler's ready word has bits for.
    TooManyJobs = "E0920",
    /// An interpretive operation (`dp * dp`) in code a task reaches.
    InterpreterInInterrupt = "E0921",
    /// An interpretive operation after a committed action, before the save, in a job another
    /// job can restart: the interpreter may yield between any two ops.
    InterpreterAfterCommit = "E0922",
    /// An interpretive region that pushes more than the 34 words of push-down list the
    /// interpreter leaves in a job's work area.
    PushDownTooDeep = "E0923",
    /// A task on `Timer::T5` with no `every`, or one over 10 cs, or one whose `every` isn't the
    /// first T5 task's, or more of them than that `every` has centiseconds.
    T5Task = "E0924",

    // Timing: budgets, periods, deadlines and load (semantics 12.2).
    /// An annotation that isn't `@budget` with one positive constant duration, once, on a sub or
    /// a state.
    BadAnnotation = "E1001",
    /// A segment of a state, or a run of a sub or task, whose WCET is over its `@budget`.
    OverBudget = "E1002",
    /// A job whose releases the compiler can't bound, an untimed sleep or starts with no rate,
    /// with no `period:`.
    PeriodNeeded = "E1003",
    /// A `period:` on a job whose every release the compiler can time.
    PeriodUnneeded = "E1004",
    /// A way round a job's code with no sleep in it, in a job other than the strictly lowest.
    NeverSleeps = "E1005",
    /// A program whose load is over its `load_limit`, or a `background` that leaves no room.
    Overload = "E1006",
    /// A job's response to a release over its `deadline:`, or with no bound to show it within.
    DeadlineMissed = "E1007",
    /// A task's response over its `every`, or a job's over its `period:` with no `deadline:`.
    PeriodOverrun = "E1008",
    /// An interrupts-off stretch or a handler run the Rupt Lock would restart the computer on.
    RuptLock = "E1009",
    /// A job run with no switch point long enough for the Night Watchman to restart the computer.
    NightWatchman = "E1010",
    /// An interrupt that can be taken later after its request than its `late:` allows: it waits
    /// for an interrupts-off stretch or a lower handler, then for every higher one.
    InterruptLate = "E1011",

    // Warnings.
    /// A check that range analysis found fails every time it runs (semantics 3.2). It stays in.
    CheckAlwaysFails = "W0002",
    /// A `~` on a literal its type holds exactly.
    UnneededTilde = "W0003",
    /// A sub declared `once` that commits nothing.
    OnceNeverCommits = "W0004",
    /// `commit` around a call or block with no `once` action in it.
    UnneededCommit = "W0005",
    /// A state's `requires` that never holds, so no `goto` can enter the state.
    RequiresNeverHolds = "W0006",
    /// A `goto … else` whose check the compiler proves holds, so its `else` never runs.
    ElseNeverRuns = "W0007",
    /// A loop with no yield point, between an action and its save: while it runs, no other job does.
    LoopWithoutYield = "W0008",
    /// A unit conversion whose product, a `dp` from a multiply by the factor, is coarser than both
    /// the value converted and, by more than a bit, the type it converts to.
    LossyConversion = "W0009",
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Severity {
    Error,
    Warning,
    Note,
}

impl Severity {
    fn as_str(self) -> &'static str {
        match self {
            Severity::Error => "error",
            Severity::Warning => "warning",
            Severity::Note => "note",
        }
    }
}

/// A span, and what to say about it if anything.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Label {
    pub span: Span,
    pub text: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
#[must_use = "a diagnostic does nothing until it is emitted"]
pub struct Diagnostic {
    pub code: Code,
    pub severity: Severity,
    pub message: String,
    /// Where it's wrong, and what's wrong there.
    pub primary: Label,
    /// Other places that explain it: "the other definition is here".
    pub secondary: Vec<Label>,
    /// Why the rule exists, in a line each.
    pub notes: Vec<String>,
    /// What to do about it.
    pub help: Option<String>,
}

impl Diagnostic {
    pub fn error(code: Code, message: impl Into<String>, span: Span, label: impl Into<String>) -> Self {
        let mut d = Self::unlabelled(code, message, span);
        d.primary.text = Some(label.into());
        d
    }

    /// An error whose primary span needs no words: the message says it all.
    pub fn unlabelled(code: Code, message: impl Into<String>, span: Span) -> Self {
        Self {
            code,
            severity: Severity::Error,
            message: message.into(),
            primary: Label { span, text: None },
            secondary: Vec::new(),
            notes: Vec::new(),
            help: None,
        }
    }

    /// A warning: worth saying, but the program still builds.
    pub fn warning(code: Code, message: impl Into<String>, span: Span, label: impl Into<String>) -> Self {
        let mut d = Self::error(code, message, span, label);
        d.severity = Severity::Warning;
        d
    }

    pub fn with_secondary(mut self, span: Span, text: impl Into<String>) -> Self {
        self.secondary.push(Label {
            span,
            text: Some(text.into()),
        });
        self
    }

    pub fn with_note(mut self, note: impl Into<String>) -> Self {
        self.notes.push(note.into());
        self
    }

    pub fn with_help(mut self, help: impl Into<String>) -> Self {
        self.help = Some(help.into());
        self
    }

    #[must_use]
    pub fn is_error(&self) -> bool {
        self.severity == Severity::Error
    }

    /// Renders the diagnostic as text, like rustc does:
    ///
    /// ```text
    /// error[E0201]: `sum` has no parameter `c`
    ///  --> prog.moon:3:46
    ///   |
    /// 3 |     $tests::exit_with(value: sum(a: 1, b: 2, c: 3));
    ///   |                                              ^ unknown argument
    ///   |
    ///   = help: `sum` takes `a` and `b`
    /// ```
    #[must_use]
    pub fn render(&self, sources: &SourceMap) -> String {
        let mut out = String::new();
        writeln!(out, "{}[{}]: {}", self.severity.as_str(), self.code.as_str(), self.message).unwrap();

        // Labels in the primary's file are shown together; others get a section of their own.
        let mut sections: Vec<Vec<(&Label, bool)>> = vec![vec![(&self.primary, true)]];
        for label in &self.secondary {
            match sections.iter_mut().find(|s| s[0].0.span.file == label.span.file) {
                Some(section) => section.push((label, false)),
                None => sections.push(vec![(label, false)]),
            }
        }

        let max_line = sections
            .iter()
            .flatten()
            .map(|(label, _)| sources.file(label.span.file).line_col(label.span.lo).0)
            .max()
            .unwrap_or(1);
        let gutter = max_line.to_string().len();
        let pad = " ".repeat(gutter);

        for (i, section) in sections.iter().enumerate() {
            let first = section[0].0.span;
            let arrow = if i == 0 { "-->" } else { ":::" };
            writeln!(out, "{pad}{arrow} {}", sources.location(first)).unwrap();
            writeln!(out, "{pad} |").unwrap();
            render_section(&mut out, sources, section, gutter);
        }

        if !self.notes.is_empty() || self.help.is_some() {
            writeln!(out, "{pad} |").unwrap();
        }
        for note in &self.notes {
            writeln!(out, "{pad} = note: {note}").unwrap();
        }
        if let Some(help) = &self.help {
            writeln!(out, "{pad} = help: {help}").unwrap();
        }
        out
    }
}

/// Proof that an error was reported. Only `Diagnostics::emit` makes one, so a node that stands
/// in for a mistake, such as `ExprKind::Error`, can't exist without its error.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ErrorReported(());

/// Where a pass reports what it finds. It reads as a slice of the diagnostics so far.
#[derive(Debug, Default)]
pub struct Diagnostics {
    list: Vec<Diagnostic>,
}

impl Diagnostics {
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }

    /// Reports an error.
    pub fn emit(&mut self, diagnostic: Diagnostic) -> ErrorReported {
        assert!(diagnostic.is_error(), "`warn` reports a warning");
        self.list.push(diagnostic);
        ErrorReported(())
    }

    /// Reports a warning, which proves nothing went wrong.
    pub fn warn(&mut self, diagnostic: Diagnostic) {
        assert_eq!(diagnostic.severity, Severity::Warning, "`emit` reports an error");
        self.list.push(diagnostic);
    }

    /// Takes another pass's diagnostics, keeping their order.
    pub fn append(&mut self, other: Diagnostics) {
        self.list.extend(other.list);
    }

    /// Proof that an error has been reported, if one has: for a pass that meets a type that
    /// failed to resolve in an earlier one.
    #[must_use]
    pub fn error_reported(&self) -> Option<ErrorReported> {
        self.has_errors().then_some(ErrorReported(()))
    }

    pub fn has_errors(&self) -> bool {
        self.list.iter().any(Diagnostic::is_error)
    }

    /// How many errors have been reported.
    #[must_use]
    pub fn error_count(&self) -> usize {
        self.list.iter().filter(|d| d.is_error()).count()
    }

    /// Sorts them into source order, whichever pass found them.
    pub fn sort(&mut self) {
        self.list.sort_by_key(|d| (d.primary.span.file, d.primary.span.lo));
    }
}

impl std::ops::Deref for Diagnostics {
    type Target = [Diagnostic];

    fn deref(&self) -> &[Diagnostic] {
        &self.list
    }
}

/// Prints each source line that has a label, with its labels underneath. A label on several
/// lines is underlined to the end of its first line.
fn render_section(out: &mut String, sources: &SourceMap, labels: &[(&Label, bool)], gutter: usize) {
    let file = sources.file(labels[0].0.span.file);
    let mut lines: Vec<usize> = labels.iter().map(|(l, _)| file.line_index(l.span.lo)).collect();
    lines.sort();
    lines.dedup();

    let mut previous = None;
    for line in lines {
        if previous.is_some_and(|p| line > p + 1) {
            writeln!(out, "...").unwrap();
        }
        previous = Some(line);

        let text = file.line(line);
        writeln!(out, "{:>gutter$} | {}", line + 1, expand_tabs(text)).unwrap();

        let start = file.line_start(line);
        let mut on_line: Vec<&(&Label, bool)> = labels.iter().filter(|(l, _)| file.line_index(l.span.lo) == line).collect();
        // The primary first, then left to right.
        on_line.sort_by_key(|(l, primary)| (!primary, l.span.lo));
        for (label, primary) in on_line {
            let lo = (label.span.lo - start) as usize;
            let hi = ((label.span.hi - start) as usize).min(text.len()).max(lo);
            let indent = display_width(&text[..lo]);
            let width = display_width(&text[lo..hi]).max(1);
            let mark = if *primary { "^" } else { "-" };
            let underline = format!("{}{}", " ".repeat(indent), mark.repeat(width));
            match &label.text {
                None => writeln!(out, "{} | {underline}", " ".repeat(gutter)).unwrap(),
                Some(text) => writeln!(out, "{} | {underline} {text}", " ".repeat(gutter)).unwrap(),
            }
        }
    }
}

const TAB: &str = "    ";

fn expand_tabs(text: &str) -> String {
    text.replace('\t', TAB)
}

fn display_width(text: &str) -> usize {
    text.chars().map(|c| if c == '\t' { TAB.len() } else { 1 }).sum()
}

/// Renders every diagnostic, separated by blank lines, then a one-line summary of the errors.
#[must_use]
pub fn render_all(diagnostics: &[Diagnostic], sources: &SourceMap) -> String {
    let mut out = String::new();
    for diagnostic in diagnostics {
        out.push_str(&diagnostic.render(sources));
        out.push('\n');
    }
    match diagnostics.iter().filter(|d| d.is_error()).count() {
        0 => {}
        1 => out.push_str("error: could not compile: 1 error\n"),
        n => writeln!(out, "error: could not compile: {n} errors").unwrap(),
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn span_of(sources: &SourceMap, file: crate::source::FileId, needle: &str, nth: usize) -> Span {
        let text = &sources.file(file).text;
        let lo = text.match_indices(needle).nth(nth).unwrap().0;
        let lo = crate::index::to_u32(lo);
        Span::new(file, lo, lo + crate::index::to_u32(needle.len()))
    }

    #[test]
    fn renders_primary_with_note_and_help() {
        let mut sources = SourceMap::new();
        let file = sources.add("prog.moon", "state main () {\n    let a: int = b;\n}\n");
        let diagnostic = Diagnostic::error(
            Code::Syntax,
            "unknown variable `b`",
            span_of(&sources, file, "b;", 0),
            "not found",
        )
        .with_note("names must be declared before use")
        .with_help("declare `b` with `let`");
        // The span is `b;`; trim it to `b`.
        let mut diagnostic = diagnostic;
        diagnostic.primary.span.hi -= 1;

        assert_eq!(
            diagnostic.render(&sources),
            "\
error[E0002]: unknown variable `b`
 --> prog.moon:2:18
  |
2 |     let a: int = b;
  |                  ^ not found
  |
  = note: names must be declared before use
  = help: declare `b` with `let`
"
        );
    }

    #[test]
    fn renders_secondary_labels_in_line_order() {
        let mut sources = SourceMap::new();
        let text = "sub f() {}\n\n\n\n\n\n\n\n\nsub f() {}\n";
        let file = sources.add("dup.moon", text);
        let diagnostic = Diagnostic::error(
            Code::Syntax,
            "`f` is defined twice",
            span_of(&sources, file, "f", 1),
            "defined again",
        )
        .with_secondary(span_of(&sources, file, "f", 0), "first defined here");

        assert_eq!(
            diagnostic.render(&sources),
            "\
error[E0002]: `f` is defined twice
  --> dup.moon:10:5
   |
 1 | sub f() {}
   |     - first defined here
...
10 | sub f() {}
   |     ^ defined again
"
        );
    }

    #[test]
    fn renders_labels_in_other_files_and_at_end_of_file() {
        let mut sources = SourceMap::new();
        let a = sources.add("a.moon", "\tx(");
        let b = sources.add("b.moon", "sub x() {}");
        let end = Span::new(a, 3, 3);
        let diagnostic = Diagnostic::error(Code::Syntax, "unexpected end of file", end, "expected `)`")
            .with_secondary(span_of(&sources, b, "x", 0), "`x` is here");

        assert_eq!(
            diagnostic.render(&sources),
            "\
error[E0002]: unexpected end of file
 --> a.moon:1:4
  |
1 |     x(
  |       ^ expected `)`
 ::: b.moon:1:5
  |
1 | sub x() {}
  |     - `x` is here
"
        );
    }

    #[test]
    fn summarises_errors() {
        let mut sources = SourceMap::new();
        let file = sources.add("t", "ab");
        let d = Diagnostic::unlabelled(Code::Syntax, "bad", Span::new(file, 0, 1));
        let rendered = render_all(&[d.clone(), d], &sources);
        assert!(rendered.ends_with("\nerror: could not compile: 2 errors\n"), "{rendered}");
        assert!(rendered.contains("1 | ab\n  | ^\n"), "{rendered}");
    }
}

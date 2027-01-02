//! How errors render. The wording and the carets are reviewed here until the harness's
//! `.stderr` snapshots (phase 0c) take over.

use compiler::{Options, compile};
use indoc::indoc;
use syntax::SourceMap;

fn render(text: &str) -> String {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", text);
    compile(sources, entry, Options::default()).render_diagnostics()
}

#[test]
fn errors_in_several_functions_are_all_reported() {
    let text = indoc! {"
        state main () {
            $tests::exit_with(value: missing);
        }

        sub f() -> int {
            return g();
        }
    "};
    assert_eq!(
        render(text),
        indoc! {"
            error[E0104]: unknown name `missing`
             --> main.moon:2:30
              |
            2 |     $tests::exit_with(value: missing);
              |                              ^^^^^^^ not a parameter or a `let` in scope

            error[E0105]: unknown sub `g`
             --> main.moon:6:12
              |
            6 |     return g();
              |            ^ nothing by this name to call

            error: could not compile: 2 errors
        "}
    );
}

#[test]
fn recursion_points_at_every_call_in_the_cycle() {
    let text = indoc! {"
        state main () {
            $tests::exit_with(value: even(n: 1)); done;
        }

        sub even(n: int) -> int {
            return odd(n: n);
        }

        sub odd(n: int) -> int {
            return even(n: n);
        }
    "};
    assert_eq!(
        render(text),
        indoc! {"
            error[E0401]: recursion isn't supported: even -> odd -> even
              --> main.moon:10:12
               |
             6 |     return odd(n: n);
               |            --------- `even` calls `odd` here
            ...
            10 |     return even(n: n);
               |            ^^^^^^^^^^ `odd` calls `even` here
               |
               = note: each sub has one static workspace, so it can't be called again while it's running

            error: could not compile: 1 error
        "}
    );
}

#[test]
fn a_syntax_error_stops_before_resolution() {
    let text = indoc! {"
        state main () {
            let x = ;
            $tests::exit_with(value: missing);
        }
    "};
    let rendered = render(text);
    assert!(rendered.starts_with("error[E0002]: unexpected `;`"), "{rendered}");
    assert!(!rendered.contains("E0104"), "{rendered}");
}

/// A chain of `states` states after `main`, each going to the next, the last `done`.
fn chain(states: usize) -> String {
    let mut text = String::from("state main () { goto s1; }\n");
    for i in 1..states {
        text.push_str(&format!("state s{i} () {{ goto s{}; }}\n", i + 1));
    }
    text.push_str(&format!("state s{states} () {{ done; }}\n"));
    text
}

/// A job's resume table, two words a point, is in one bank: 511 points compile, `MAIN.start` and
/// `main` among them, and the 512th is an error at the state that has it, never a table that runs
/// into the next bank.
#[test]
fn a_job_has_at_most_511_restart_points() {
    assert_eq!(render(&chain(509)), "");
    let rendered = render(&chain(510));
    assert_eq!(
        rendered,
        indoc! {"
            error[E0817]: the job `MAIN` has 512 restart points, and a job has at most 511
               --> main.moon:511:7
                |
            511 | state s510 () { done; }
                |       ^^^^ `s510` is the first state past them
                |
                = note: a restart point is each state's entry, arms and waits too: the job's resume table, a 2CADR each, is in one bank of 1023 words

            error: could not compile: 1 error
        "}
    );
}

/// `states` states in a chain, state `i` with `adds(i)` checked additions, about 9 words of code
/// each.
fn heavy_chain(states: usize, adds: impl Fn(usize) -> usize) -> String {
    let mut text = String::from("state main () { goto s1(a: 0); }\n");
    for i in 1..=states {
        text.push_str(&format!("state s{i} (a: int) {{\n    var b: int = a;\n"));
        for _ in 0..adds(i) {
            text.push_str("    b = b + 1;\n");
        }
        if i < states {
            text.push_str(&format!("    goto s{}(a: b);\n}}\n", i + 1));
        } else {
            text.push_str("    done;\n}\n");
        }
    }
    text
}

/// A state's code goes in one bank, and the program's in the banks the runtime leaves: E0819
/// says which part didn't fit, and for a program too big, which parts are the largest.
#[test]
fn the_program_must_fit_in_fixed_memory() {
    assert_eq!(
        render(&heavy_chain(1, |_| 130)),
        indoc! {"
            error[E0819]: `s1` takes 1045 words of fixed memory, more than a bank holds
             --> main.moon:2:7
              |
            2 | state s1 (a: int) {
              |       ^^ a state's, sub's or `run`'s code, with its constants, goes in one bank
              |
              = note: a bank has room for 1023 words; split it into states or subs

            error: could not compile: 1 error
        "}
    );
    assert_eq!(
        render(&heavy_chain(110, |i| 24 + (i * 5) % 17)),
        indoc! {"
            error[E0819]: the program's code needs at least 30949 words of fixed memory, and it has 27696
                --> main.moon:2994:7
                 |
            2994 | state s84 (a: int) {
                 |       ^^^ `s84` is the first part that doesn't fit
                 |
                 = note: the largest parts: `s27` 341 words, `s44` 341 words, `s78` 341 words, `s95` 341 words, `s10` 340 words, `s61` 340 words, `s3` 333 words, `s20` 333 words, `s54` 333 words, `s71` 333 words

            error: could not compile: 1 error
        "}
    );
}

/// A goto or call to a body in the same bank is near, a word: a state can call a sub in its bank
/// more times than it could if every call were far, three words each.
#[test]
fn calls_in_one_bank_are_near() {
    let calls = "    f();\n".repeat(400);
    let text = format!("sub f() {{ }}\nstate main () {{\n{calls}    done;\n}}\n");
    assert_eq!(render(&text), "");
}

/// The fresh start sets every var in one bank: E0819 points at the first var past it.
#[test]
fn the_vars_first_values_must_fit_in_a_bank() {
    let vars: String = (1..=400).map(|i| format!("var g{i}: int = {i};\n")).collect();
    let text = format!("{vars}state main () {{ done; }}\n");
    assert_eq!(
        render(&text),
        indoc! {"
            error[E0819]: the vars' first values take 1164 words of fixed memory to set, more than a bank holds
               --> main.moon:353:5
                |
            353 | var g353: int = 353;
                |     ^^^^ `g353` is the first var whose value doesn't fit
                |
                = note: the fresh start sets every var to its first value, in one bank of 1023 words

            error: could not compile: 1 error
        "}
    );
}

/// The job, task and program tables are in fixed-fixed: E0819 points at the first past them.
#[test]
fn the_tables_must_fit_in_fixed_fixed() {
    // `U`, which nothing schedules, has no row, so it doesn't move the first that doesn't fit.
    let tasks: String = std::iter::once("task U { sub run() { } }\n".to_string())
        .chain((1..=35).map(|i| format!("task T{i} {{ sub run() {{ }} }}\n")))
        .collect();
    let arms: String = (1..=35)
        .map(|i| format!("    $task::schedule_at(which: T{i}, time: $clock::now() + 5cs);\n"))
        .collect();
    let text = format!("{tasks}state main () {{\n{arms}    done;\n}}\n");
    assert_eq!(
        render(&text),
        indoc! {"
            error[E0819]: too many jobs, tasks and programs: their tables take 237 words of fixed-fixed memory, and there are 129
              --> main.moon:19:16
               |
            19 | task T18 { sub run() { } }
               |                ^^^ `T18` is the first that doesn't fit
               |
               = note: a job takes 7 words of the tables, a task 6 and a program 3

            error: could not compile: 1 error
        "}
    );
}

/// The TC Trap (E0308): `CA` costs 2 mct and sets no flag, `XCH` 2 and sets it, so 206 of either
/// in a row runs 412 mct, past the 410 a window allows; the `XCH`s run on into the first
/// value's `XCH` before them and the exit's `TC` after. 205 `CA`s are 410, and compile.
#[test]
fn a_run_the_tc_trap_would_restart_on_is_refused() {
    let asm = |insn: &str, n: usize| {
        let line = format!("    @asm(effect: repeatable) {insn} (x);\n").repeat(n);
        format!("state main () {{\n    var x: int = 1;\n{line}    $tests::exit_with(value: x);\n    done;\n}}\n")
    };
    assert_eq!(render(&asm("CA", 205)), "");
    let first = |text: String| text.lines().take(8).collect::<Vec<_>>().join("\n");
    assert_eq!(
        first(render(&asm("CA", 206))),
        indoc! {"
            error[E0308]: the TC Trap would restart the program in the code this `@asm` is in
             --> main.moon:3:5
              |
            3 |     @asm(effect: repeatable) CA (x);
              |     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ in this code
              |
              = note: the verifier found a run of 412 mct with no instruction that sets the TC Trap's flag (`TC`, `TCF`, `CS`, `DXCH`, `TS`, `XCH`), from item 5, past its 410
              = note: yaAGC restarts the AGC when 5 ms pass with no `TC`-like instruction, or with only those; the limit is 410 mct either way"}
    );
    assert!(render(&asm("XCH", 206)).contains("found a run of 415 mct of only instructions that set the TC Trap's flag"));
}

/// Bank 02 has the runtime's code, then the template's and, in a program that calls it, `VAGREE`:
/// nothing a program declares grows it, so no diagnostic covers it, and yaYUL writes what doesn't
/// fit over the bank's start with no error. This fails first when the runtime grows there.
#[test]
fn the_largest_bank02_fits() {
    use compiler::banks::{TEMPLATE_BANK02, VAGREE_WORDS, bank02_room};
    assert!(
        TEMPLATE_BANK02 + VAGREE_WORDS <= bank02_room(),
        "bank 02 has {} words for the template's {TEMPLATE_BANK02} and VAGREE's {VAGREE_WORDS}",
        bank02_room()
    );
}

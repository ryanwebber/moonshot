# Diagnostic codes

Every error and warning the compiler reports has a code (warnings are `W` codes, and don't stop the build). This table maps each code to its rule and to the
test that covers it. A rule with no code isn't enforced, and a code with no test isn't tested
(architecture.md section 9). The codes are the variants of `syntax::Code`
(`crates/syntax/src/diagnostic.rs`), and `crates/moonshot/tests/codes.rs` checks that every one
has a row here and that the tests it names report it.

The hundreds group codes by the phase that reports them. Errors stop the build at the end of a
phase: syntax errors stop it before names are resolved, and name and type errors stop it before
the analyses.

A test built to stress the runtime (a task every 1 cs, a 1 cs poll) may name E1006 to
E1009 in an `expect-timing:` line (`harness::plan`): its build doesn't make those findings
errors, and the test fails unless each one named is found.

| Code | Rule | Test |
|---|---|---|
| **Front end** | | |
| E0001 | A character that isn't part of any token | `err_invalid_character` |
| E0002 | A syntax error | `err_syntax` |
| E0004 | A form that parses but has no meaning yet (a pattern inside `Some` other than a name or `_`) | `err_option_patterns` |
| E0005 | A number literal has more digits than any value could need (at most 38) | `err_number_too_long` |
| E0006 | A `0o` number with a digit that isn't octal, or none | `err_bad_octal` |
| **Names and types** | | |
| E0101 | A name (a sub, a state or a `type`) is defined once in a module (the standard library's `MAIN` and `OnError` among its entry module's), and no sub or state takes the name of a runtime state, `abort` or `restart` (semantics 6.6) | `err_duplicate_function`, `err_type_items`, `err_define_runtime_state`, `err_job_scope` |
| E0102 | A program has a `state main` | `err_no_main` |
| E0103 | A type name must be a known type (`int`, `bool`, `sp<Bk>`, `dp<Bk>`, with a unit `sp<Bk, u>`, or a `type` item in the module, or `$m::T` one in module `$m`) | `err_unknown_type`, `err_type_items`, `err_module_type_path` |
| E0104 | A name must be a parameter, `let`, `var` or `for` counter in scope, or a `const` | `err_unknown_name`, `err_const_unknown` |
| E0105 | A called sub must exist | `err_unknown_sub` |
| E0106 | A module (`$name::`) must exist | `err_unknown_module`, `err_module_type_path` |
| E0107 | A parameter is declared once | `err_duplicate_parameter` |
| E0108 | A state can't be called; states are entered with `goto` (phase 3) | `err_call_to_state` |
| E0109 | `main` must be a state with no parameters, no `requires` and no `exits`: the program starts there with nothing to give it and nothing to come back to | `err_main_is_a_sub`, `err_main_has_parameters`, `err_requires_on_main`, `err_main_has_exits` |
| E0110 | An expression has the type its place needs: a `let` its declared type, an argument its parameter's, a condition `bool`, an operator its operands' | `err_type_mismatch`, `err_match_arm_types`, `err_record_type` |
| E0111 | Only a `var` can be assigned, by `=` or by an `@asm` instruction that writes its operand. A state's parameters are read-only too: `goto` gives the next state new ones | `err_assign_to_let`, `err_asm_writes_parameter`, `err_assign_state_param` |
| E0112 | A number converts implicitly only to a type that holds every value it can have: the same precision or wider, at the same scale or larger (semantics 2.4). A ranged type (semantics 2.5) also holds every value the other range has: a wider one needs `clamp` or `as` | `err_scale_sum_too_wide`, `err_scale_product_is_dp`, `err_scale_int_product_to_int`, `err_scale_argument_narrower`, `err_scale_return_dp`, `err_match_arm_types`, `err_const_type`, `err_ranged_types` |
| E0113 | A literal with a fraction has a numeric type around it to give its scale: a declared type, the other operand, or an `as` | `err_scale_untyped_fraction` |
| E0114 | `as` converts a number to a number; `bool` isn't one | `err_scale_cast_bool` |
| E0115 | `sp` and `dp` take one scale, written `Bk` (`sp<B3>`, `dp<B-6>`), and then a unit if they have one (`sp<B9, m/s>`); `int`, `bool` and a `type` alias take none; only a number type has a range (`int in 0..7`) | `err_scale_bad_type_argument`, `err_unit_in_scale_slot`, `err_type_items`, `err_ranged_types` |
| E0116 | A scale, written or computed (a product adds its operands' scales), is within ±1000 | `err_scale_out_of_range` |
| E0117 | A unit is made of the named units (semantics 2.2), each with a power from 2 to 9 written after it (`m/s2`); programs can't define more | `err_unit_unknown` |
| E0118 | Units agree: `+`, `-` and comparisons take one unit on both sides, a value has its place's unit (a `let`, a parameter, a return), a literal with no unit is plain, and a `for` range or `while` bound is plain, and a type range's ends are in its type's unit (semantics 2.2, 2.5, 3.1) | `err_unit_add_dimensions`, `err_unit_add_same_dimension`, `err_unit_argument`, `err_unit_compare`, `err_unit_literal_missing`, `err_unit_literal_wrong`, `err_unit_quotient_mismatch`, `err_unit_conversion`, `err_ranged_types`, `err_wait_time` |
| E0119 | `as` never converts between dimensions: `m` to `m/s` | `err_unit_cast_dimension` |
| E0120 | A `type` item can't take a built-in type's name (`int`, `bool`, `sp`, `dp`) | `err_type_items` |
| E0121 | A type isn't defined in terms of itself | `err_type_items`, `err_record_items` |
| E0122 | `Enum::Name` or `$m::Enum::Name` names a variant the enum has | `err_enum_items`, `err_module_type_path` |
| E0123 | An `enum`'s variants have different names | `err_enum_items` |
| E0124 | A `const` isn't defined in terms of itself, directly or through other `const`s | `err_const_cycle` |
| E0125 | A `const`'s value is a literal, another `const`, or minus either (`-A`). Arithmetic on constants isn't supported yet (ir.md, deferrals). A module-level `var`'s first value is one too, an enum variant, or a record, `vec`, `Some` or `None` of them. A job's `on_error` is an `OnError::` variant | `err_const_value`, `err_job_header`, `err_var_value` |
| E0126 | A record's fields have different names | `err_record_items` |
| E0127 | `r.f` and `R { f: … }` name a field the record has | `err_record_fields` |
| E0128 | A record literal gives every field | `err_record_fields` |
| E0129 | A record literal gives each field once | `err_record_fields` |
| E0130 | Only a record has fields, and a record literal names a record type | `err_record_fields` |
| E0131 | An assignment's target is a `var`, or a field or component of one; a module-level `var` is assigned whole | `err_record_assign` |
| E0132 | `None` takes its type from its place, which must be an `Option` | `err_option_none` |
| E0133 | A `vec`'s index is a constant 0, 1 or 2 (a variable index waits for ranged types) | `err_vec_index` |
| E0134 | Only a `vec` is indexed | `err_vec_index` |
| E0135 | A vector literal has three components | `err_vec_literal` |
| E0136 | A value is at most 255 words: each module-level `var`, local, parameter and return value, and every value an expression makes, such as a record only a field of is read. The MIR and LIR address a word of a value with a byte | `err_value_too_long` |
| E0137 | A program that defines any of `noun`, `load`, `verb` and `change_program` defines all four, as the DSKY job calls them: `sub noun(number: $dsky::NounNumber) -> bool`, `sub load(number: $dsky::NounNumber) -> bool`, `sub verb(number: $dsky::VerbNumber) -> bool` and `state change_program (number: $dsky::ProgramNumber)` with no exits. A program that defines none gets the runtime's nouns and OPR ERR for the rest | `err_dsky_hooks` |
| E0140 | `as` between two units of one dimension whose factor no `sp` holds, even rounded (`mct8` to `s8`) | `err_unit_conversion` |
| E0141 | A `pad var` is made of numbers, `sp`, `dp`, `int` and `time`, and records, `vec`s and `mat`s of them: no `bool`, enum, `Option`, handle or ranged number, since the ground can load any word | `err_pad_type` |
| E0142 | A `downlist` place has as many words as its slot's pairs, two a pair: it goes out whole, as it is | `err_downlist_words` |
| E0143 | A `downlist` slot is filled once, across every block of the program | `err_downlist_twice` |
| E0144 | A `downlist` slot is one runtime/interface.moon's `extern downlist` names | `err_downlist_slot` |
| **Calls and returns** | | |
| E0201 | An argument names a parameter of the callee, and a job's header a field of a job | `err_unknown_argument`, `err_clamp_and_check_arguments`, `err_job_header` |
| E0202 | An argument is given once, and a job's field too | `err_duplicate_argument`, `err_job_header` |
| E0203 | Every parameter gets an argument, and every job a `priority` | `err_missing_argument`, `err_clamp_and_check_arguments`, `err_job_header` |
| E0204 | A call used as a value must return one | `err_void_call_as_value` |
| E0205 | A sub with no return type returns no value | `err_unexpected_return_value` |
| E0206 | A sub with a return type returns a value | `err_missing_return_value` |
| E0207 | Every path through a sub with a return type ends in `return` (found on MIR, so a path after a `return` or a `done` is no path) | `err_missing_return` |
| E0208 | A literal fits in its type: an `sp<B3>` holds values strictly between -8 and 8, an `int` -16383 to 16383, and a ranged type its range, so a job's priority is 1 to 31 | `err_literal_out_of_range`, `err_scale_literal_too_large`, `err_ranged_types`, `err_job_priority` |
| E0209 | A literal is exact in its type, after any conversion to its place's unit: `0.1m/s` as an `sp<B9, m/s>` lies between 0.09375 and 0.125, and `15ms` as a `cs` is 1.5. The message names the two nearest values; a `~` in front, `~0.1m/s`, accepts the nearer | `err_inexact_literal` |
| **`@asm`** | | |
| E0301 | The instruction is one the compiler knows (`agc::isa`) | `err_asm_unknown_instruction` |
| E0302 | The operand is the kind the instruction takes: a variable or erasable symbol for erasable memory, a code symbol for a jump | `err_asm_operand`, `err_asm_symbol_kind` |
| E0303 | `@asm` names only symbols the runtime defines (`agc::runtime::Symbol`), and not `FBANK`, which the compiler's far transfers write | `err_asm_unknown_symbol`, `err_asm_fbank` |
| E0304 | An `@asm` declaration is `effect: repeatable` or `effect: once`, given at most once | `err_asm_declaration` |
| E0305 | An `@asm` `TS` that can overflow (after an add, a call or a label), or a `CCS`, has an instruction to skip onto: what follows is the compiler's code, so the skip can land on data or inside a two-word instruction | `err_asm_skip` |
| E0306 | WCET bounds every way through code an `@asm` is in: a call into the runtime goes on only by the way the interface declares for it, so a `TC SWRETURN`, which only `SAVE` comes back through, leaves the code with no end | `err_asm_unbounded` |
| E0307 | The overlay verifier follows code an `@asm` is in as it follows the compiler's own: a `TC SAVE` must follow `CAF` of the routine's CADR or of a table, as a lowered save does; and code reads A, L or Q only where it has written them since the last yield, dispatch or restart, which keep none of them | `err_asm_unchecked`, `err_asm_register_at_entry`, `err_asm_register_across_yield` |
| E0308 | The TC Trap restarts the AGC when a 5 ms window holds no instruction that sets its flag (`TC`, `TCF`, `CS`, `DXCH`, `TS`, `XCH`, and the one after a taken `BZF`), or only such instructions: no path through code an `@asm` is in may run more than 410 mct either way, nor loop with only one kind | `diagnostics::a_run_the_tc_trap_would_restart_on_is_refused` |
| **Analyses** | | |
| E0401 | No recursion, direct or mutual: each sub has one static workspace | `err_recursion`, `err_mutual_recursion` |
| **Effects and `commit`** | | |
| E0410 | Calling a `once` sub, or running a plain `@asm`, takes `commit` where it happens: `commit f(…)` or a `commit { … }` block, inside `once` subs too (semantics 6.4) | `err_commit_missing` |
| E0411 | A sub that commits an action is declared `once`: `sub f(…) once -> T` | `err_commit_in_repeatable_sub` |
| E0412 | Nothing can fail between a committed action and the state's `goto` or `done`: no check range analysis keeps, no call to a sub that can fail. That includes the `goto`'s arguments and `at` time, later statements in the same `commit` block, and, in a `once` sub, what follows its action up to its `return` (semantics 6.4). A `goto restart` there is a failure too: the restart runs the state again (semantics 6.6) | `err_could_fire_twice`, `err_restart_after_commit` |
| E0413 | The effects between a sub's `)` and `->` are known words (only `once` today), each written once; `repeatable` is the default and isn't written | `err_bad_effect` |
| E0420 | A `goto` to a state with exits has a `then` saying what happens on each, and one to a state with none has no `then`. A state with exits that goes to itself, or an arm that goes back to its own state, hands the pending return on and writes no `then` (semantics 6.7) | `err_then_missing` |
| E0421 | The arms of a `then` handle each of the target's exits exactly once, and only those, each binding a name or `_` for every value of its exit, or `..` for none | `err_arms_not_exhaustive` |
| E0422 | `exit name(…)` names an exit of the state it's in, which declares each exit once; in an arm, of the state the arm is written in. A sub has no exits. The values are given like a `goto`'s arguments, and checked with the same codes | `err_undeclared_exit` |
| E0423 | Every path through an arm ends in `goto`, `done`, `goto abort(…)` or `goto restart(…)`: an arm is a state of its own, with nothing after it (found on MIR, as for E0503) | `err_arm_falls_off` |
| E0424 | An arm commits no action: no `commit`, no `once` call and no plain `@asm` in it. A restart reruns the arm from its start | `err_commit_in_arm` |
| E0425 | No state reaches itself through `goto … then`s, from a state or an arm of it to the target: each saves a return until the target exits, so a cycle would need unbounded memory | `err_then_cycle` |
| E0426 | `then goto X(…);` is only for a target with one exit that carries no values | `err_short_then` |
| **Control flow** | | |
| E0501 | A state ends with `done` or `goto`, never `return` | `err_return_in_state` |
| E0502 | Only a state can be `done` | `err_done_in_sub` |
| E0503 | Every path through a state ends in `done` or `goto` | `err_missing_done` |
| E0504 | A `for` range and a `while` bound are constants, and so are a type range's ends | `err_not_constant`, `err_ranged_types` |
| E0505 | A `for` range isn't empty: `lo..hi` needs `lo <= hi`, and so does a type range | `err_empty_range`, `err_ranged_types` |
| E0506 | A `while` bound is at least 1 | `err_bad_bound` |
| **Checks** | | |
| E0601 | `saturate(e)` is around a `+`, `-`, `/` or `as`, and `wrap(e)` around a `+` or `-`, that doesn't already saturate or wrap | `err_nothing_to_saturate` |
| E0602 | An `alarm`, `check`, `goto abort` or `goto restart` code that isn't a whole number written out, or that a program can't raise: 0, beyond 14 bits, or in the compiler's checks' block (030xx) or the runtime's (011xx, 012xx) | `err_bad_alarm_code`, `err_const_alarm_code` |
| E0603 | `clamp` with constant ends and `lo` above `hi` | `err_empty_clamp` |
| **`match`** | | |
| E0701 | A `match` is exhaustive: some arm matches every value of the scrutinee's type. The message lists what no arm covers | `err_match_not_exhaustive` |
| E0702 | Every arm of a `match` can be reached: the arms above it don't already match all it would | `err_match_unreachable_arm` |
| E0703 | A pattern can match the scrutinee's type: `true` and `false` a `bool`, `Enum::Variant` that enum; `_` matches anything | `err_match_bad_pattern` |
| **States and restarts** | | |
| E0804 | Only a state can `goto`: a sub runs to completion (semantics 4) | `err_goto_in_sub` |
| E0805 | `goto` names a state, of the program's: a job's own states only from its block | `err_goto_not_a_state`, `err_job_scope` |
| E0808 | `goto S(a: x, ..)` keeps the other parameters of the state it is in, so it goes only to that state (semantics 6.2) | `err_goto_rest_other_state` |
| E0810 | A state's `requires` is repeatable: it reads only the state's parameters, never a module-level `var`, and calls only repeatable subs, with no `commit`, `once` call, `$core::start`/`stop`, `var` read or plain `@asm` (semantics 6.5) | `err_requires_not_repeatable`, `err_requires_request`, `err_requires_var` |
| E0811 | A plain `goto` into a state with a `requires` must be proven to meet it, by range analysis or by an `if` around it that tests the same thing; otherwise write `goto S(…) else { … }` (semantics 6.5) | `err_requires_unproven` |
| E0812 | Every path through a `goto … else` block leaves the state, by `goto` (perhaps to `abort` or `restart`) or `done`. `alarm` records and goes on, so it isn't enough (semantics 6.5) | `err_goto_else_falls_through` |
| E0813 | A `goto … else` goes to a state with a `requires`: with none, the `else` never runs | `err_goto_else_no_requires` |
| E0814 | A state's `requires` is one braced list, `requires { a, b }`: not a bare `requires a`, and not given twice (semantics 6.5). Its `exits` is one braced list too, given once | `err_requires_clause`, `err_exits_clause` |
| E0817 | A job has at most 511 restart points: its start, each state's entry, arms and waits too. The job's resume table, a `2CADR` a point, goes in one bank of 1023 words (docs/runtime.md section 7) | `diagnostics::a_job_has_at_most_511_restart_points` |
| E0818 | The program's erasable fits in the 582 words between the runtime's `END-UE` and `LST1`: the test words, the scheduler's words for each job and task, each module-level `var` and its writer's working copy where it has one, and every workspace not in a switched bank (the subs reached from interrupt code once more, in one copy all tasks share), as `moonshot report` counts them, with each root's part and the three largest workspaces in notes. A job's own workspaces go in a switched bank, E3 to E7, when unswitched erasable runs out, if they fit whole and no other context names them (docs/runtime.md section 2) | `err_erasable_full` |
| E0819 | The program's code fits in fixed memory. Each part (a state, a `run`, a sub, a job's resume table) goes whole in one bank, with its constants, and the parts fill banks 05-37, 04 and 01 around the runtime; the job, task and program tables go in bank 03. A part bigger than a bank is named; a program that doesn't fit names the first part left over and lists the ten largest (docs/runtime.md section 2) | `diagnostics::the_program_must_fit_in_fixed_memory` |
| E0901 | A job's block holds only its states and subs, a task's only its subs (interrupt code has no states), and none takes a name its module has already: in the block, a name means the block's item first (jobs proposal, section 2) | `err_job_block`, `err_task_block` |
| E0902 | A job starts in its block's `state start ()`, a state with no parameters, `requires` or `exits`: point 1 of its resume table, which a restart before its first save resumes with nothing | `err_job_start` |
| E0903 | A `Job` or `Task` handle is a constant, a `let`, a parameter or an argument: no `var`, record field or `Option` holds one, so the jobs a root can start or stop, and the tasks it can arm, are the ones its code names (jobs proposal, 2.3) | `err_job_handle`, `err_task_handle` |
| E0904 | A state doesn't both start and stop one job before the same save: a save applies stops before starts, so the order written isn't the one run (jobs proposal, 3.2) | `err_start_and_stop` |
| E0905 | A module-level `var` has one writer in each program: of the roots that can run together (a root in no program runs with all of them), the stores to it are all in one job's or one task's code, and the others only read what its saves commit; its writers are all jobs or all tasks (semantics 8.3). An output, such as the engine, has one writer in each program: of the roots a program lists, one commands it (jobs proposal, 2.4) | `err_two_writers`, `err_two_writers_task`, `err_two_writers_program`, `err_two_writers_unlisted`, `err_two_output_writers` |
| E0906 | A task's block has a `sub run()` with no parameters and no result, called by nothing but its timer, and repeatable: a restart in it runs it again from the top, so it's neither `once` nor commits an action (jobs proposal, 1.4) | `err_task_run` |
| E0907 | A task's `on_error` is `Abort` or `Continue`: `Restart` would restart in whichever job the task interrupted (jobs proposal, 1.4) | `err_task_restart` |
| E0908 | `$task::schedule_at` names a one-shot task: the scheduler re-arms a periodic one on its grid, which arming it again would move (jobs proposal, 1.4) | `err_schedule_at_periodic` |
| E0909 | Code a task reaches doesn't `RELINT`: it runs in T3RUPT, and interrupts don't nest (jobs proposal, 2.4) | `err_relint_in_task` |
| E0910 | A state or a task's `run` doesn't disarm a task after arming it before the same save: a save applies disarms before arms, so the task would stay armed. Disarm then arm, as `$task::schedule_at` writes them, is the order the save runs (jobs proposal, 3.2) | `err_arm_and_disarm` |
| E0911 | A program declares its `number`, from 0 to 99, and no other program has it: PROG shows the selected program's number (jobs proposal, 2.4) | `err_program_number`, `err_program_number_twice` |
| E0912 | A program lists jobs and tasks of its module, each once (jobs proposal, 2.4) | `err_program_root` |
| E0913 | A program's `abort` names another program of its module, and that program lists none of its roots: an abort ends the root that failed, and selecting the abort program would start it again (jobs proposal, 4.4) | `err_program_abort`, `err_program_abort_shared` |
| E0914 | The program has at most 15 programs, `P00` among them: the runtime keeps which programs list a job or task in one word, a bit for each but `P00` (jobs proposal, 2.4) | `err_too_many_programs` |
| E0915 | Each job of an abort program outranks every job in no abort program, `MAIN` included, so nothing else runs while the outputs are unsafe (jobs proposal, 2.4) | `err_abort_priority` |
| E0916 | An abort program's job doesn't wait, commit an action (a `once` call or a plain `@asm`), run interpretive code (`dp * dp`, `/` by a `dp`, `dot`, `cross`) or reach a check range analysis leaves in: it runs in one stretch, a restart redoes it from its last save, and an abort while an abort program is selected keeps the selection. An abort program's task isn't held to it: it can't command an output (E0909), and an abort in it ends that task alone, so what the job made safe stays safe (jobs proposal, 2.4) | `err_abort_code` |
| E0917 | Only a root some program lists commands an output: no abort program would make it safe, and an abort doesn't stop a root in no program (jobs proposal, 2.4) | `err_output_outside_programs` |
| E0918 | A job or task some program lists doesn't start or arm, by name, a root that only programs it never runs in list: such a request takes only while one of the root's programs is selected, so it's refused every time. The caller runs in the programs that list it and those its own code selects; one in no program may run in any (jobs proposal, 3.2 and decision 5) | `err_always_refused` |
| E0919 | A module-level `var` a task stores to is at most two words: a job reads it with one `DCA`, which the task's end save can't come between. A job's `var` may be any length, since its saves publish it under `INHINT` and jobs don't interrupt each other (semantics 8.3). The rule is deliberately stricter than it needs to be: a longer `var` that only tasks read would be safe, since tasks don't interrupt each other, but one rule that needn't look at the readers is simpler, and splitting the `var` costs little | `err_task_var_too_long` |
| E0920 | The program starts at most 14 jobs, `MAIN` and `DSKY` among them: the dispatch finds the job to run in the scheduler's ready word, a bit for each job row (docs/runtime.md, the scheduler). A job nothing starts has no row | `err_too_many_jobs` |
| E0921 | Code a task reaches doesn't run interpretive code (`dp * dp`, `/` by a `dp`, `dot`, `cross`): the interpreter's state and work area are a job's, kept in its slot across a switch, and a task runs inside T3RUPT, which may have interrupted a job in the middle of its own interpretive code (vectors-and-maths proposal, 8) | `err_dp_times_dp_in_task` |
| E0922 | In a job that another job can restart (`goto restart`, or a failed check under `OnError::Restart`), interpretive code (`dp * dp`, `/` by a `dp`, `dot`, `cross`) doesn't run after a committed action and before its state saves, itself or in a sub called there: the interpreter may yield between any two ops, and a restart at that yield would run the action again (the once rule, E0412, across roots; W0008 is the loops' form, which can drop their yield) | `err_dp_times_dp_after_commit` |
| E0923 | Each interpretive region keeps what it pushes within the 34 words of push-down list in its job's interpreter area, 0D to 33D: the interpreter keeps its own registers in 34D to 42D and never checks the depth, so a deeper push would overwrite them with no alarm. The compiler measures each region's depth from the ops it emits, the most words on the list at once (vectors-and-maths proposal, 7.2); `moonshot report` gives the deepest. Today's interpretive code (`dp * dp`) pushes nothing, so no program reaches it yet | `pushdown::a_region_past_the_limit_is_refused` |
| E0924 | A task on `Timer::T5` has an `every` of at most 10 cs, since T5RUPT comes at least every 100 ms, which the Rupt Lock check counts on (jobs proposal, 2.2 and 10). Several T5 tasks are a round (semantics 8.2): they share one `every`, and there are no more of them than it has centiseconds, since T5RUPT runs one a slot, each slot at least 1 cs | `err_t5_task`, `err_t5_task_every` |
| **Timing** | | |
| E1001 | `@budget` is the one annotation. It goes before a `sub` or a `state` (a task's `sub run()` among them), once, and holds one positive literal duration in `mct`, `ms`, `cs` or `s`. A budget counts in thirds of an MCT (1 mct is 3, 1 ms 256, 1 cs 2560), so a fraction of a third needs a `~`, which rounds it down (E0209 without one) | `err_budget_place` |
| E1002 | Each segment of a state with a `@budget`, in every job's copy, and each run of a sub or a task's `run` with one, has a WCET within it. The WCET includes the runtime's calls at the program's sizes, so adding a job or task can break a budget that held: the error lists the calls on the worst path. `budget_fits` runs budgets that hold | `err_budget` |
| E1003 | A job declares `period:` when the compiler can't bound how often it's released: a cycle of its states passes a `wait_until`, a `wait(for:)` that can be under 1 cs or a sleep in `@asm`, or what starts it is in a cycle of requests. The period is then the least time between two of those releases (load.md 6.4). MAIN comes from the prelude and can't declare one: a `wait_until` loop in `main` moves into a job that does. `request_cycle_sleeps` declares the periods a cycle of requests needs | `err_period_needed`, `err_main_wait_until`, `err_request_cycle_task`, `load::a_cycle_through_an_untimed_sleep_needs_a_period` |
| E1004 | A job declares `period:` only when E1003 asks for one: where the compiler times every release, there's nothing to declare (load.md 6.4) | `err_period_unneeded`, `load::a_period_with_nothing_to_declare` |
| E1005 | A job can't go round its code without sleeping, unless it's the strictly lowest job of every program it runs in, which takes the slack: otherwise its load has no bound and no job below it would run (load.md 6.5). Nor can a task select again before its select's walk ends, its steps with the interrupts that come while they run: a select mid-walk starts the walk again, and no job is dispatched until it ends (load.md 5.5). `slack_job` loops in the lowest job; `select_task_every` selects from a task just slower than its walk | `err_never_sleeps`, `err_select_storm`, `load::a_job_that_never_sleeps_above_another` |
| E1006 | A program's `background` is below its `load_limit` (100 when left out), so its jobs and tasks have room to run. Each program's worst-case load, its jobs', tasks', interrupts' and `background` shares summed, is within its `load_limit`, and its interrupts alone leave the jobs some of the CPU; the error says by how much it's over (load.md 7). `load_fits` is within its limit | `err_overload`, `err_interrupt_overload`, `err_background_over_limit`, `load::an_overload_says_by_how_much` |
| E1007 | A job that declares `deadline:` responds to each start and each wake within it: from the release to the end of the activation it starts, counting what can run first (higher jobs, every task and interrupt, the select walks, one lower job's run to its next switch point, the longest interrupts-off stretch) and the program's `background` (load.md 8). The error says by how much it's over, or that the response has no bound, which isn't reported again after an E1006 or E1003. `deadline_met` holds | `err_deadline`, `load::a_deadline_a_higher_job_holds_up`, `load::responses_within_their_limits` |
| E1008 | A task's run ends within its `every` of its due tick, and a job that declares `period:` with no `deadline:` responds to each wake within its period (load.md 8.2, 8.3). The error says by how much it's over, or that the response has no bound. `timing_header` holds its period | `err_task_overrun`, `err_period_overrun`, `load::a_task_another_task_holds_up`, `load::a_period_jobs_and_interrupts_hold_up` |
| E1009 | The Rupt Lock (load.md 9.1). Each stretch with interrupts off, the runtime's included, ends within 2464 mct, with the program's `background`: it can start as T5RUPT comes due, 100 ms after the last interrupt, and must end, with a restart it makes, within 140 ms of it. Each interrupt's run, T3RUPT's with every task and wake that can come due in it, ends within 139 ms, and so does each T5 task's run with its T5RUPT's. A stretch that never ends is an error too. The error says by how much it's over. `rupt_lock_arms` and `rupt_lock_tasks` hold | `err_rupt_lock`, `err_rupt_lock_tasks` |
| E1010 | The Night Watchman (load.md 9.2): each job's longest run between switch points (a yield, a sleep, its end), with the interrupts that come in it and the `background`, ends within 639 ms. Loops yield, except after a committed action in a job another can restart (W0008). The error says by how much it's over. `night_watchman_loop` holds | `err_night_watchman` |
| E1011 | An interrupt is taken later after its request than its `late:` in runtime/interface.moon allows: 12 cs for T3RUPT and T4RUPT. Handlers don't nest, so a request waits for the interrupts-off stretch or lower handler running when it comes (a T5 task runs in T5RUPT, all of it with interrupts off, and a round's one a slot), then for each higher handler that comes meanwhile, and the counters. The report's `latency:` line gives each bound, and says when DOWNRUPT can be later than its 20 ms and lose a downlist word pair, which is no error. The error says by how much it's over | `err_interrupt_late` |
| **Warnings** | | |
| W0002 | A check range analysis proves fails every time it runs: an add that always overflows, a divisor that is always 0, a value never in the range it's converted to (semantics 3.2). The check stays in | `warn_check_always_fails` |
| W0003 | A `~` is on a literal its type holds exactly (`~0.25` as an `sp<B0>`), so it accepts no rounding | `warn_tilde_unneeded` |
| W0004 | A sub declared `once` commits nothing. The declaration may be deliberate, but it's probably stale | `warn_once_never_commits` |
| W0005 | `commit` around a repeatable call, or a `commit { … }` block with nothing `once` in it, isn't needed | `warn_unneeded_commit` |
| W0006 | A state's `requires` is always false, so no `goto` can enter it (semantics 6.5) | `warn_requires_never_holds` |
| W0007 | The `else` of a `goto … else` never runs: range analysis or an `if` around it proves the arguments meet the `requires` (semantics 6.5) | `warn_else_never_runs` |
| W0008 | A loop with no yield: no job of lower priority runs while it does. In a job that another job can restart (`goto restart`, or a failed check under `OnError::Restart`), a loop that may run after a committed action, before the state saves, or in a sub called there, gets none, since that job's restart would resume this one from its last save and run the action again (jobs proposal, 2.4) | `warn_loop_without_yield` |
| W0009 | A unit conversion by `as` whose product loses precision (semantics 2.4): the multiply by the factor gives a `dp` at the summed scale, and its last bit is coarser than the value's, in one unit, and more than one bit coarser than the target's (a `dp<B28, cs>` as an `sp<B2, s>` goes through a `dp<B22, s>`, which counts 1/64 s). The help names the narrowing to write first, in the value's own unit. A target no finer than the product, or an `sp` value, doesn't warn | `warn_lossy_conversion` |

The tests are in `tests/programs/`. `err_several` checks that errors in several functions are
all reported in one run, and `crates/compiler/tests/diagnostics.rs` checks how errors render.

Retired codes aren't reused: E0402-E0404, E0801-E0803, E0806, E0807, E0809, E0815 and E0816.

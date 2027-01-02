//! What a test program expects, read from its header, and the checks against it.
//!
//! A program's leading `//` comments say what should happen:
//!
//! - `// expect: SYMBOL = N`: it compiles, runs to `EXIT`, and the erasable `SYMBOL` then holds
//!   `N` as a signed single-precision word. Repeat the line for several symbols.
//! - `// expect-error: TEXT`: compiling fails, and the rendered diagnostics contain `TEXT`.
//!   `// expect-error: LINE:COL TEXT`: compiling fails with an error whose primary span starts at
//!   `LINE:COL` and whose headline (`error[E0201]: message`) contains `TEXT`. Repeat the line for
//!   several errors; each must match. A line that names a diagnostic (it has a location, or
//!   contains `error[`) stands for one: there must be as many errors as there are such lines, so
//!   a spurious extra error fails the test.
//! - `// expect-timeout: SECONDS`: it runs, and doesn't reach `EXIT` within `SECONDS` of AGC
//!   time.
//! - `// expect-alarm: CODE...`: up to three octal alarm codes, what `FAILREG` holds when the run
//!   reaches `EXIT`: the first failed check, the second, and the most recent. It may stand alone
//!   or go with `expect:` lines. Without it, a run that reaches `EXIT` must leave `FAILREG`
//!   clear, so a check that fails unexpectedly fails the test, except for a FAILREG word an
//!   `expect:` line names.
//! - `// restart-at: POINT, hit N` or `// restart-at: POINT, hit N, after C cycles`, perhaps with
//!   a comment after ` #`: a restart
//!   test (semantics 16.6). Besides the normal run, the program runs once more for each such
//!   line, with a GOJAM forced the `N`th time it reaches `POINT` (or `C` MCTs after), and must
//!   still do what its `expect:` lines say. `POINT` is one the compiler names (`state.entry`,
//!   `state.body`, `state.save`: see the compiler's
//!   `points` module) or a label of the runtime, such as `T3WAKE`. The GOJAM must happen.
//!
//! - `// max-time: 130s`: a run that ends at `EXIT` may take up to this much AGC time, rather
//!   than 10 s, before it fails for not reaching it: for a flight. It goes with `expect:` lines
//!   or none.
//! - `// sweep-allowance: 3.6x # why`: the restart sweep (`tests/programs/restart/`) may cost this
//!   many times its budgets, in cycles run, for a program whose runs after a GOJAM must go on far
//!   longer than the undisturbed run, for a reason the line gives. Give the least that passes, so
//!   that any more growth still fails.
//! - `// keys: V35E`: DSKY keys to press while it runs, from 0.1 s of AGC time on, one every
//!   0.2 s (see [`crate::dsky`] for the key letters). Several lines press their keys in turn.
//!   `// keys: at 35s +00500E` presses its keys from that time on instead, for a key the crew
//!   keys only once the DSKY asks for it; the lines after it follow on from its keys.
//! - `// key-gap: 6cs`: press them that far apart instead (`s` or `cs`): faster than the crew's least
//!   gap, for a restart test that the sweep's budget keeps short, whose keys never wait behind a
//!   key's answer (runtime/pinball/pinball.agc, KEYRUPT1), or the queue overflows.
//! - `// input: AT CHANNEL VALUE`: at `AT` of AGC time (`1.5s` or `150cs`), write `VALUE` to the
//!   input channel `CHANNEL`, both octal, as the switch or panel behind it would, raising the
//!   interrupt that goes with it: KEYRUPT1 for 15, MARKRUPT for 16 (the ROD switch is its bits 6
//!   and 7), none for 30 to 33. It goes with any expectation of a run.
//! - `// expect-dsky: FIELD SHOWS`: when the run ends, the DSKY field `FIELD` (`PROG`, `VERB`,
//!   `NOUN`, `R1`, `R2` or `R3`) shows `SHOWS`: its digits, `_` for a blank one, and a
//!   register's sign first (`+`, `-` or `_` for none), as `VERB 35` or `R1 +00123`; `blank` is a
//!   field with nothing lit. It goes with any expectation of a run.
//! - `// expect-lamps: PROG`: at `EXIT` the lights word lights exactly these lamps (see
//!   [`crate::dsky::LAMPS`]; `none` for none), sent to the DSKY yet or not. It goes with `expect:`
//!   lines or none.
//! - `// expect-lights: OPRERR KEYREL`: when the run ends, the last write to channel 011 lights
//!   exactly these of the lights the computer drives itself (see
//!   [`crate::dsky::CHANNEL_LIGHTS`]; `none` for none, or no write). It goes with any
//!   expectation of a run.
//! - `// expect-timing: E1006 E1008`: the load check finds these (a worst case that really is
//!   too much, in a test that stresses the runtime), which are then notes and not errors. Only
//!   E1006 to E1009 and E1011 may be named, each must be found, and every other finding is
//!   still an error. It goes with any expectation.
//! - `// world: altitude 100m, mass 7000kg`: the run has a world (see [`crate::world`]): the LM
//!   starts from this state, THRUST drains into its descent engine, the RCS jets on channels 5
//!   and 6 turn it, CDUX-Z hold its gimbal angles and the PIPAs count what it senses, a frame at
//!   a time. The clauses are [`Lm::parse`]'s; several lines add up. It goes
//!   with any expectation of a run.
//! - `// expect-world: rate -2.1 .. -1.9 m/s, altitude 100 .. 110 m`: with a `world:`, the LM
//!   ends the run in these ranges (inclusive): its altitude above the surface and its vertical
//!   rate (stable-member X, or along the local vertical with `gravity central`), its speed across
//!   that vertical (`horizontal 0 .. 1 m/s`), the jets' thrusting time over the run, summed over the jets (`jet-time 2 .. 4 s`), and
//!   the trim gimbal's angles (`trim-pitch 0.5 .. 1 deg`, `trim-roll -1 .. 0 deg`);
//!   and `holds 0 10 0 deg within 1.5 deg from 8s`, that in every frame from 8 s on each gimbal
//!   angle is within 1.5 deg of its own; `turns 2 0 0 deg/s within 0.5 deg/s from 5s to 7s`, that
//!   in every frame from 5 to 7 s each body rate (about X, Y and Z) is within 0.5 deg/s of its
//!   own (`holds` takes a `to` too); `needles 0 10 0 deg within 0.5 deg from 2s`, that in every
//!   frame from 2 s on each FDAI error needle shows the error of the LM's attitude to that one,
//!   in body axes as the rope turns it, within 0.5 deg (see [`crate::world`]; an error past the
//!   rope's limit of 384 pulses shows as the limit); `isolated-requests 0 .. 0`, how many frames
//!   asked for a jet the isolation valves closed (channel 32); and `touchdown 54 .. 62 s`,
//!   `touchdown-rate -1.2 .. -0.8 m/s` and `touchdown-horizontal 0 .. 1 m/s`, that the LM first
//!   touched the surface in that window of the run, at that vertical rate and speed across the
//!   vertical (see [`world::Touchdown`]), failing if it never did. A clause is optional; several
//!   lines add up. For the
//!   truth the rope can't read. `position TESTW0 TESTW1 TESTW2 m within 30 m` and `velocity
//!   TESTW3 TESTW4 TESTW5 cm/s within 0.3 m/s` check the rope's own estimate against it: the
//!   three words, read at the end as signed whole metres (altitude, Y, Z) or cm/s, are within
//!   that distance of the world's position or velocity; with `from X Y Z m` (`position TESTW0
//!   TESTW1 TESTW2 m from -74317 0 502707 m within 5 m`) the words count from that point, for a
//!   position too far out for a word. `at TESTW6 cs` says when the estimate
//!   is for, in the rope's centiseconds: the world's state then, between its frames, rather
//!   than at the end (where the rope has run on since it wrote the words); `at TESTW6 cs from
//!   690 s` counts them from 690 s, for a flight longer than a word's 163 s.
//! - `// radar: range 476, velocity 12288 12288 12288, discretes 0`: what the landing radar
//!   answers the whole run, for a test with no world (a world's radar answers from its model):
//!   the RNRAD count each RADARUPT loads for the range and the three velocity selects, and
//!   channel 33's LR bits 5-9 as the AGC reads them (octal; 0 is all good), as
//!   [`Radar::parse`] reads them. Each clause is optional. It goes with any expectation of a run.
//! - `// expect-channel: CHANNEL MASK VALUE`, all octal: when the run ends, the last write to the
//!   output channel `CHANNEL`, masked with `MASK`, is `VALUE` (+0 if nothing wrote it), as
//!   `11 30000 20000` for the engine off. Repeat the line for more channels or bits. It goes
//!   with any expectation of a run.
//! - `// pad: NAME = VALUE`: before each run, the pad var `NAME` holds `VALUE`, as the ground
//!   would load it (docs/proposals/pad-load.md 4): the compiler turns `VALUE` into words as it
//!   would the var's first value, and the harness pokes them. A program that runs needs one for
//!   each of its pad vars.
//!
//! A program with none of the `expect` lines must end in `goto $tests::pass`. Whatever its
//! header says, a run that ends in `goto $tests::fail(code: n)` fails the test with the code.
//!
//! A program that fails to compile can also have a snapshot of its rendered diagnostics beside
//! it, `<name>.stderr`, and one that compiles with warnings must: so a warning that comes or goes
//! shows in the diff. `MOONSHOT_BLESS=1` writes or rewrites the snapshots.

use std::path::{Path, PathBuf};

use agc::runtime::{FAILREG_WORDS, TEST_END_WORDS, TestEnd};

use crate::{
    dsky::{self, CHANNEL_LIGHTS, Field, Key, lamp_names, names, parse_keys, parse_lamps, parse_names},
    oracle::{Action, Observation, Script, When, cycles},
    world::{self, Frame, Lm, Radar},
};

pub const BLESS_ENV: &str = "MOONSHOT_BLESS";

/// The runtime's lights word, `DSPTAB +11D`, as the program names it: bit 15 says `DSPOUT` has
/// still to send it, the rest are the lamps.
const LIGHTS: &str = "PROGLITE";

#[derive(Debug, Clone, PartialEq)]
pub enum Expectation {
    Values(Vec<(String, i16)>),
    /// No `expect` lines: it must run to `EXIT` through `goto $tests::pass`.
    Pass,
    Errors(Vec<ExpectedError>),
    Timeout {
        seconds: f64,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExpectedError {
    /// 1-based line and column of the error's primary span.
    pub at: Option<(u32, u32)>,
    pub text: String,
}

/// The compiler's output, as the harness needs it. The test crate builds this from `compile()`,
/// so the harness doesn't depend on the compiler.
#[derive(Debug, Clone)]
pub enum CompileOutcome {
    /// `warnings` is how its warnings render, if it has any.
    Compiled {
        assembly: String,
        warnings: Option<String>,
        /// The points a `restart-at:` can name, each with the labels it stands for.
        points: Vec<(String, Vec<String>)>,
    },
    Failed {
        diagnostics: Vec<Diagnostic>,
        rendered: String,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Diagnostic {
    pub severity: Severity,
    /// The stable code, such as `E0201`.
    pub code: String,
    /// 1-based line and column of the primary span, when the diagnostic has one.
    pub at: Option<(u32, u32)>,
    pub message: String,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Severity {
    Error,
    Warning,
    Note,
}

impl Diagnostic {
    /// The first line the renderer prints for it: `error[E0201]: message`.
    #[must_use]
    pub fn headline(&self) -> String {
        let severity = match self.severity {
            Severity::Error => "error",
            Severity::Warning => "warning",
            Severity::Note => "note",
        };
        format!("{severity}[{}]: {}", self.code, self.message)
    }
}

#[derive(Debug, Clone)]
pub struct TestPlan {
    pub path: PathBuf,
    pub expectation: Expectation,
    /// What `FAILREG`'s words hold at `EXIT`: the alarm codes, then +0s.
    pub alarms: [u16; 3],
    /// Its `restart-at:` lines, a run each.
    pub restarts: Vec<RestartAt>,
    /// The keys its `keys:` lines press, in order.
    pub keys: Vec<Key>,
    /// Where a `keys: at T` line's keys start in `keys`, and its `T` in seconds.
    pub key_times: Vec<(usize, f64)>,
    /// Its `key-gap:` line: the seconds from one key to the next.
    pub key_gap: f64,
    /// Its `input:` lines: a time in seconds, a channel and the value written to it.
    pub inputs: Vec<Input>,
    /// Its `expect-lamps:` line: the lamps the lights word must light at `EXIT`.
    pub lamps: Option<u16>,
    /// Its `expect-lights:` line: the lights channel 011 must light at the end.
    pub lights: Option<u16>,
    /// Its `expect-channel:` lines.
    pub channels: Vec<ChannelBits>,
    /// Its `expect-dsky:` lines: a field and what it shows.
    pub dsky: Vec<(Field, String)>,
    /// The codes its `expect-timing:` line names: E1006 to E1009 and E1011.
    pub timing: Vec<String>,
    /// Its `expect-world:` lines: where the world's LM ends.
    pub world_end: Option<WorldBounds>,
    /// Its `world:` lines: the LM the run starts with.
    pub world: Option<Lm>,
    /// Its `radar:` line: what the landing radar answers.
    pub radar: Option<Radar>,
    /// Its `pad:` lines: a pad var's name and the value the ground loads, as source.
    pub pad: Vec<(String, String)>,
    /// Its `max-time:` line: the AGC seconds a run to `EXIT` may take.
    pub max_seconds: Option<f64>,
    /// Its `sweep-allowance:` line: how many times the restart sweep's budgets this program may
    /// spend, 1 without one.
    pub sweep_allowance: f64,
}

/// An `expect-channel:` line: the last write to `channel`, masked with `mask`, is `value`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ChannelBits {
    pub channel: u16,
    pub mask: u16,
    pub value: u16,
}

impl ChannelBits {
    /// `CHANNEL MASK VALUE`, all octal.
    fn parse(text: &str) -> Result<Self, String> {
        let words: Vec<&str> = text.split_whitespace().collect();
        let [channel, mask, value] = words[..] else {
            return Err("needs `CHANNEL MASK VALUE`, all octal, as `11 30000 20000`".into());
        };
        let (channel, mask, value) = (octal(channel, 0o777)?, octal(mask, 0o77777)?, octal(value, 0o77777)?);
        if value & !mask != 0 {
            return Err(format!("`{value:o}` has bits outside the mask `{mask:o}`"));
        }
        Ok(Self { channel, mask, value })
    }
}

fn octal(word: &str, max: u16) -> Result<u16, String> {
    u16::from_str_radix(word, 8)
        .ok()
        .filter(|&n| n <= max)
        .ok_or_else(|| format!("`{word}` isn't an octal number up to {max:o}"))
}

/// An `expect-world:` line: where the world's LM is when the run ends, each clause a range, and
/// how it held its attitude and what RCS it used on the way.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct WorldBounds {
    /// Altitude, m: stable-member X.
    pub altitude: Option<(f64, f64)>,
    /// The vertical rate, m/s: the velocity's X.
    pub rate: Option<(f64, f64)>,
    /// The speed across the vertical, m/s.
    pub horizontal: Option<(f64, f64)>,
    /// The trim gimbal's pitch and roll angles, deg.
    pub trim_pitch: Option<(f64, f64)>,
    pub trim_roll: Option<(f64, f64)>,
    /// The jets' thrusting time over the run, s, summed over the jets.
    pub jet_time: Option<(f64, f64)>,
    /// The attitudes the LM holds and the body rates it turns at, each over a stretch of time.
    pub holds: Vec<Hold>,
    /// The exchanges that requested a jet the isolation valves closed, over the run.
    pub isolated_requests: Option<(f64, f64)>,
    /// When the LM first reached the surface, s, and its vertical rate and its speed across
    /// the vertical then, m/s.
    pub touchdown: Option<(f64, f64)>,
    pub touchdown_rate: Option<(f64, f64)>,
    pub touchdown_horizontal: Option<(f64, f64)>,
    /// An attitude whose error the FDAI's needles show from a time on.
    pub needles: Option<Hold>,
    /// The rope's position, in m, and velocity, in cm/s, against the world's.
    pub position: Option<Estimate>,
    pub velocity: Option<Estimate>,
    /// The word holding the time the estimate is for, cs, and the seconds it counts from; the
    /// end without it.
    pub at: Option<(String, f64)>,
}

/// A frame's speed across the local vertical, m/s.
fn horizontal(frame: &Frame) -> f64 {
    let speed2: f64 = frame.velocity.iter().map(|v| v * v).sum();
    (speed2 - frame.climb * frame.climb).max(0.0).sqrt()
}

/// Three words holding the rope's estimate of a world vector, and how far off it may be.
#[derive(Debug, Clone, PartialEq)]
pub struct Estimate {
    pub words: [String; 3],
    /// What the words count from, in the world's unit: a vector too big for a word is written as
    /// its difference from this one.
    pub from: [f64; 3],
    /// The distance allowed, m or m/s.
    pub within: f64,
}

impl Estimate {
    /// `A B C UNIT within N LIMIT`, or `A B C UNIT from X Y Z UNIT within N LIMIT`.
    fn parse(value: &str, unit: &str, limit: &str) -> Option<Self> {
        let (words, within) = value.split_once(" within ")?;
        let (words, from) = match words.split_once(" from ") {
            Some((words, from)) => {
                let from: Vec<f64> = from
                    .trim()
                    .strip_suffix(unit)?
                    .split_whitespace()
                    .map(|n| n.parse::<f64>().ok())
                    .collect::<Option<_>>()?;
                (words, <[f64; 3]>::try_from(from).ok()?)
            }
            None => (words, [0.0; 3]),
        };
        let words: Vec<&str> = words.trim().strip_suffix(unit)?.split_whitespace().collect();
        let within = within
            .trim()
            .strip_suffix(limit)?
            .trim()
            .parse::<f64>()
            .ok()
            .filter(|n| *n >= 0.0)?;
        let words = <[&str; 3]>::try_from(words).ok()?.map(str::to_string);
        Some(Self { words, from, within })
    }

    /// The words, each `scale` of the world's unit, plus `from`.
    fn read(&self, observation: &Observation, scale: f64) -> Result<[f64; 3], String> {
        let mut got = self.from;
        for (got, word) in got.iter_mut().zip(&self.words) {
            *got += f64::from(
                observation
                    .value(word)
                    .ok_or_else(|| format!("`{word}` wasn't read"))?
                    .as_i16(),
            ) * scale;
        }
        Ok(got)
    }
}

/// `holds X Y Z deg within D deg from T s`: in every frame from `T` s on, each gimbal angle is
/// within `D` of its own; `turns P Q R deg/s within D deg/s from T s`, each body rate (about X, Y
/// and Z) within `D` of its own. Either may end with `to U s`: the frames up to `U` s.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Hold {
    /// The gimbal angles, deg: outer (CDUX), inner (CDUY), middle (CDUZ); or the body rates,
    /// deg/s.
    pub attitude: [f64; 3],
    pub turns: bool,
    pub within: f64,
    pub from: f64,
    pub to: Option<f64>,
}

impl Hold {
    fn parse(value: &str, turns: bool) -> Option<Self> {
        let unit = if turns { "deg/s" } else { "deg" };
        let (attitude, rest) = value.split_once(&format!("{unit} within "))?;
        let (within, rest) = rest.split_once(&format!("{unit} from "))?;
        let (from, to) = match rest.split_once(" to ") {
            Some((from, to)) => (from, Some(to.trim().strip_suffix('s')?.trim().parse().ok()?)),
            None => (rest, None),
        };
        let attitude: Vec<f64> = attitude.split_whitespace().map(str::parse).collect::<Result<_, _>>().ok()?;
        Some(Self {
            attitude: attitude.try_into().ok()?,
            turns,
            within: within.trim().parse().ok().filter(|within: &f64| *within >= 0.0)?,
            from: from.trim().strip_suffix('s')?.trim().parse().ok()?,
            to,
        })
    }

    /// The frame from `from` on (to `to`) furthest from what is held: its time, the axis and
    /// how far, deg or deg/s.
    fn worst(&self, frames: &[Frame]) -> Option<(f64, usize, f64)> {
        frames
            .iter()
            .filter(|frame| {
                let at = cycle_seconds(frame.cycle);
                at >= self.from && self.to.is_none_or(|to| at <= to)
            })
            .flat_map(|frame| {
                let got = if self.turns {
                    frame.rate
                } else {
                    world::gimbals(&frame.attitude)
                };
                (0..3).map(move |axis| {
                    let off = got[axis].to_degrees() - self.attitude[axis];
                    let off = if self.turns {
                        off
                    } else {
                        (off + 180.0).rem_euclid(360.0) - 180.0
                    };
                    (cycle_seconds(frame.cycle), axis, off.abs())
                })
            })
            .max_by(|a, b| a.2.total_cmp(&b.2))
    }

    /// As a `needles` clause: the frame from `from` on whose needle is furthest from the error
    /// of its attitude to the one held, in body axes and limited as the rope limits it
    /// ([`world::body_error`], [`world::NEEDLE_LIMIT`]): its time, the axis, what the needle
    /// shows and the error, deg.
    fn worst_needle(&self, frames: &[Frame]) -> Option<(f64, usize, f64, f64)> {
        let commanded = self.attitude.map(f64::to_radians);
        let limit = world::NEEDLE_LIMIT * world::NEEDLE_STEP;
        frames
            .iter()
            .filter(|frame| cycle_seconds(frame.cycle) >= self.from)
            .flat_map(|frame| {
                let error = world::body_error(&frame.attitude, commanded);
                (0..3).map(move |axis| {
                    let shows = f64::from(frame.needles[axis]) * world::NEEDLE_STEP;
                    (
                        cycle_seconds(frame.cycle),
                        axis,
                        shows,
                        error[axis].to_degrees().clamp(-limit, limit),
                    )
                })
            })
            .max_by(|a, b| (a.2 - a.3).abs().total_cmp(&(b.2 - b.3).abs()))
    }

    /// Where the stretch starts and ends, for a message.
    fn stretch(&self) -> String {
        match self.to {
            Some(to) => format!("{} to {} s", self.from, to),
            None => format!("{} s on", self.from),
        }
    }
}

fn cycle_seconds(cycle: u64) -> f64 {
    #[allow(clippy::cast_precision_loss)]
    let cycle = cycle as f64;
    cycle / crate::oracle::CYCLES_PER_SECOND
}

impl WorldBounds {
    /// Comma-separated clauses, `altitude LO .. HI m`, `rate LO .. HI m/s`, `horizontal LO .. HI
    /// m/s`, `jet-time LO .. HI s`, `trim-pitch LO .. HI deg`, `trim-roll LO .. HI deg`,
    /// `isolated-requests LO .. HI`, `touchdown LO .. HI s`, `touchdown-rate LO .. HI m/s`,
    /// `touchdown-horizontal LO .. HI m/s`, `holds X Y Z deg within D deg from T s [to U s]`, `turns P Q
    /// R deg/s within D deg/s from T s [to U s]`, `needles X Y Z deg within D deg from T s`,
    /// `position A B C m [from X Y Z m] within N m`, `velocity A B C cm/s within N m/s` and `at WORD cs`; several
    /// lines add up.
    fn parse(&mut self, text: &str) -> Result<(), String> {
        for clause in text.split(',').map(str::trim).filter(|clause| !clause.is_empty()) {
            let (key, value) = clause.split_once(' ').unwrap_or((clause, ""));
            if key == "holds" || key == "turns" {
                let unit = if key == "turns" { "deg/s" } else { "deg" };
                let hold = Hold::parse(value, key == "turns").ok_or_else(|| {
                    format!("`{clause}` needs `{key} X Y Z {unit} within D {unit} from T s`, and maybe `to U s`")
                })?;
                self.holds.push(hold);
                continue;
            }
            if key == "needles" {
                let hold = Hold::parse(value, false)
                    .filter(|hold| hold.to.is_none())
                    .ok_or_else(|| format!("`{clause}` needs `needles X Y Z deg within D deg from T s`"))?;
                self.needles = Some(hold);
                continue;
            }
            if key == "at" {
                let (word, from) = match value.split_once(" from ") {
                    Some((word, from)) => (word, from.trim().strip_suffix('s').and_then(|s| s.trim().parse::<f64>().ok())),
                    None => (value, Some(0.0)),
                };
                let word = word
                    .strip_suffix("cs")
                    .map(str::trim)
                    .filter(|word| !word.is_empty() && !word.contains(' '));
                let (Some(word), Some(from)) = (word, from) else {
                    return Err(format!("`{clause}` needs `at WORD cs` or `at WORD cs from T s`"));
                };
                self.at = Some((word.to_string(), from));
                continue;
            }
            let (estimate, unit, limit) = match key {
                "position" => (&mut self.position, "m", "m"),
                "velocity" => (&mut self.velocity, "cm/s", "m/s"),
                _ => (&mut None, "", ""),
            };
            if !unit.is_empty() {
                *estimate = Some(
                    Estimate::parse(value, unit, limit)
                        .ok_or_else(|| format!("`{clause}` needs `A B C {unit} within N {limit}`"))?,
                );
                continue;
            }
            let range = |unit: &str| {
                let (lo, hi) = value.strip_suffix(unit).and_then(|range| range.split_once(".."))?;
                let (lo, hi) = (lo.trim().parse::<f64>().ok()?, hi.trim().parse::<f64>().ok()?);
                (lo <= hi).then_some((lo, hi))
            };
            let (slot, unit) = match key {
                "altitude" => (&mut self.altitude, "m"),
                "rate" => (&mut self.rate, "m/s"),
                "horizontal" => (&mut self.horizontal, "m/s"),
                "jet-time" => (&mut self.jet_time, "s"),
                "trim-pitch" => (&mut self.trim_pitch, "deg"),
                "trim-roll" => (&mut self.trim_roll, "deg"),
                "isolated-requests" => (&mut self.isolated_requests, ""),
                "touchdown" => (&mut self.touchdown, "s"),
                "touchdown-rate" => (&mut self.touchdown_rate, "m/s"),
                "touchdown-horizontal" => (&mut self.touchdown_horizontal, "m/s"),
                _ => return Err(format!("unknown clause `{clause}`")),
            };
            *slot = Some(range(unit).ok_or_else(|| format!("`{clause}` needs `LO .. HI {unit}`, LO at most HI"))?);
        }
        Ok(())
    }

    /// The words the checks read.
    fn words(&self) -> impl Iterator<Item = &str> {
        [&self.position, &self.velocity]
            .into_iter()
            .flatten()
            .flat_map(|estimate| estimate.words.iter().map(String::as_str))
            .chain(self.at.as_ref().map(|(word, _)| word.as_str()))
    }

    /// The last frame's state against the ranges, every frame's attitude against the hold, and
    /// the rope's estimate against the world.
    fn check(&self, observation: &Observation) -> Result<(), String> {
        let frames = &observation.world;
        let last = frames.last().ok_or("`expect-world:`: the world never stepped")?;
        let mut mismatches: Vec<String> = [
            ("altitude", self.altitude, last.altitude, "m"),
            ("rate", self.rate, last.climb, "m/s"),
            ("horizontal speed", self.horizontal, horizontal(last), "m/s"),
            ("jet time", self.jet_time, last.jet_time, "s"),
            ("trim pitch", self.trim_pitch, last.gimbal[0].to_degrees(), "deg"),
            ("trim roll", self.trim_roll, last.gimbal[1].to_degrees(), "deg"),
            (
                "requests for isolated jets",
                self.isolated_requests,
                f64::from(last.isolated_requests),
                "",
            ),
        ]
        .into_iter()
        .filter_map(|(name, range, got, unit)| {
            let (lo, hi) = range?;
            (!(lo..=hi).contains(&got)).then(|| {
                let got = if unit.is_empty() {
                    format!("{got}")
                } else {
                    format!("{got:.3} {unit}")
                };
                let unit = if unit.is_empty() { String::new() } else { format!(" {unit}") };
                format!("the world's {name} at the end is {got}, expected {lo} .. {hi}{unit}")
            })
        })
        .collect();
        let touchdown = [
            ("time", self.touchdown, "s", last.touchdown.map(|t| t.seconds)),
            ("vertical rate", self.touchdown_rate, "m/s", last.touchdown.map(|t| t.climb)),
            (
                "horizontal speed",
                self.touchdown_horizontal,
                "m/s",
                last.touchdown.map(|t| t.horizontal),
            ),
        ];
        let expected = touchdown.iter().filter(|(_, range, ..)| range.is_some());
        if last.touchdown.is_none() && expected.clone().next().is_some() {
            mismatches.push("the LM never touched down".to_string());
        }
        for (name, range, unit, got) in expected {
            if let (Some((lo, hi)), Some(got)) = (range, got)
                && !(lo..=hi).contains(&got)
            {
                mismatches.push(format!(
                    "the touchdown's {name} is {got:.3} {unit}, expected {lo} .. {hi} {unit}"
                ));
            }
        }
        for hold in &self.holds {
            match hold.worst(frames) {
                None => mismatches.push(format!("the run has no frame from {}", hold.stretch())),
                Some((at, axis, off)) if off > hold.within && hold.turns => mismatches.push(format!(
                    "at {at:.2} s the body rate about {} is {off:.2} deg/s from {} deg/s, more than {} deg/s ({})",
                    ["X", "Y", "Z"][axis],
                    hold.attitude[axis],
                    hold.within,
                    hold.stretch()
                )),
                Some((at, axis, off)) if off > hold.within => mismatches.push(format!(
                    "at {at:.2} s the {} gimbal is {off:.2} deg from {} deg, more than {} deg ({})",
                    ["outer", "inner", "middle"][axis],
                    hold.attitude[axis],
                    hold.within,
                    hold.stretch()
                )),
                Some(_) => {}
            }
        }
        if let Some(needles) = &self.needles {
            match needles.worst_needle(frames) {
                None => mismatches.push(format!("the run ended before {} s, where the needles start", needles.from)),
                Some((at, axis, shows, error)) if (shows - error).abs() > needles.within => mismatches.push(format!(
                    "at {at:.2} s the {} needle shows {shows:.2} deg for an error of {error:.2} deg, more than {} deg off",
                    ["P", "Q", "R"][axis],
                    needles.within
                )),
                Some(_) => {}
            }
        }
        let (position, velocity, when) = match &self.at {
            None => (last.position, last.velocity, "at the end".to_string()),
            Some((word, from)) => {
                let cs = observation
                    .value(word)
                    .ok_or_else(|| format!("`{word}` wasn't read"))?
                    .as_i16();
                let at = from + f64::from(cs) / 100.0;
                let (position, velocity) = world_at(frames, at)?;
                (position, velocity, format!("at {at:.2} s"))
            }
        };
        for (name, estimate, scale, truth, unit) in [
            ("position", &self.position, 1.0, position, "m"),
            ("velocity", &self.velocity, 0.01, velocity, "m/s"),
        ] {
            let Some(estimate) = estimate else { continue };
            let got = estimate.read(observation, scale)?;
            let miss = got
                .iter()
                .zip(truth)
                .map(|(got, truth)| (got - truth).powi(2))
                .sum::<f64>()
                .sqrt();
            if miss > estimate.within {
                let [a, b, c] = got;
                let [x, y, z] = truth;
                mismatches.push(format!(
                    "the rope's {name} ({a:.2}, {b:.2}, {c:.2}) is {miss:.3} {unit} from the world's \
                     ({x:.2}, {y:.2}, {z:.2}) {when}, expected within {} {unit}",
                    estimate.within
                ));
            }
        }
        if mismatches.is_empty() {
            Ok(())
        } else {
            Err(mismatches.join("\n  "))
        }
    }
}

/// The world's position and velocity at `seconds`, straight between the frames either side.
fn world_at(frames: &[Frame], seconds: f64) -> Result<([f64; 3], [f64; 3]), String> {
    let after = frames
        .iter()
        .position(|frame| cycle_seconds(frame.cycle) >= seconds)
        .ok_or_else(|| format!("the world ended before {seconds} s"))?;
    let later = &frames[after];
    let Some(earlier) = after.checked_sub(1).map(|i| &frames[i]) else {
        return Ok((later.position, later.velocity));
    };
    let (from, to) = (cycle_seconds(earlier.cycle), cycle_seconds(later.cycle));
    let part = (seconds - from) / (to - from);
    let between = |a: [f64; 3], b: [f64; 3]| std::array::from_fn(|i| a[i] + (b[i] - a[i]) * part);
    Ok((
        between(earlier.position, later.position),
        between(earlier.velocity, later.velocity),
    ))
}

/// An `input:` line: `value` written to the input channel `channel` at `seconds` of AGC time.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Input {
    pub seconds: f64,
    pub channel: u16,
    pub value: u16,
}

impl Input {
    /// `AT CHANNEL VALUE`: `AT` in `s` or `cs`, the others octal.
    fn parse(text: &str) -> Result<Self, String> {
        let mut parts = text.split_whitespace();
        let (Some(at), Some(channel), Some(value), None) = (parts.next(), parts.next(), parts.next(), parts.next()) else {
            return Err("needs `AT CHANNEL VALUE`, as `1.5s 16 00040`".into());
        };
        let seconds = seconds(at)?;
        Ok(Self {
            seconds,
            channel: octal(channel, 0o777)?,
            value: octal(value, 0o77777)?,
        })
    }
}

/// A time, in `s` or `cs`, in seconds.
fn seconds(at: &str) -> Result<f64, String> {
    match (at.strip_suffix("cs"), at.strip_suffix('s')) {
        (Some(cs), _) => cs.parse::<f64>().map(|cs| cs / 100.0),
        (None, Some(s)) => s.parse::<f64>(),
        (None, None) => return Err(format!("`{at}` needs a unit, `s` or `cs`")),
    }
    .map_err(|e| format!("bad time `{at}`: {e}"))
}

/// A `restart-at:` line: a GOJAM `after` MCTs past the `hit`th arrival at `point`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RestartAt {
    pub point: String,
    pub hit: usize,
    pub after: u64,
}

impl std::fmt::Display for RestartAt {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "restart-at: {}, hit {}", self.point, self.hit)?;
        if self.after > 0 {
            write!(f, ", after {} cycles", self.after)?;
        }
        Ok(())
    }
}

impl RestartAt {
    /// `POINT, hit N` or `POINT, hit N, after C cycles`, then perhaps a comment: ` # why`.
    fn parse(text: &str) -> Result<Self, String> {
        let text = text.split_once(" #").map_or(text, |(text, _comment)| text);
        let mut parts = text.split(',').map(str::trim);
        let point = parts.next().filter(|p| !p.is_empty()).ok_or("needs a point")?;
        let hit = parts
            .next()
            .and_then(|p| p.strip_prefix("hit "))
            .and_then(|n| n.trim().parse().ok())
            .filter(|&n: &usize| n > 0)
            .ok_or("needs `hit N` after the point, N from 1")?;
        let after = match parts.next() {
            None => 0,
            Some(p) => p
                .strip_prefix("after ")
                .and_then(|p| p.strip_suffix(" cycles"))
                .and_then(|n| n.trim().parse().ok())
                .ok_or("the last part is `after C cycles`")?,
        };
        if parts.next().is_some() {
            return Err("too many parts".into());
        }
        Ok(Self {
            point: point.to_string(),
            hit,
            after,
        })
    }
}

/// The load check's codes an `expect-timing:` line may name: the ones a worst case that really is
/// too much makes (load.md 17), not declarations or unbounded rates.
pub const TIMING_NOTES: [&str; 5] = ["E1006", "E1007", "E1008", "E1009", "E1011"];

impl TestPlan {
    pub fn parse(path: &Path, source: &str) -> Result<Self, String> {
        let mut values = Vec::new();
        let mut errors = Vec::new();
        let mut timeout = None;
        let mut max_seconds = None;
        let mut sweep_allowance = None;
        let mut alarms = None;
        let mut restarts = Vec::new();
        let mut keys = Vec::new();
        let mut key_times = Vec::new();
        let mut key_gap = None;
        let mut dsky = Vec::new();
        let mut lamps = None;
        let mut inputs = Vec::new();
        let mut lights = None;
        let mut timing = Vec::new();
        let mut channels = Vec::new();
        let mut world: Option<String> = None;
        let mut world_end: Option<WorldBounds> = None;
        let mut radar = None;
        let mut pad = Vec::new();
        for line in source.lines().map_while(|line| line.trim().strip_prefix("//")) {
            let line = line.trim();
            if let Some(rest) = line.strip_prefix("expect:") {
                let (symbol, value) = rest.split_once('=').ok_or_else(|| format!("bad `expect:` line: {line}"))?;
                let value = value.trim().parse().map_err(|e| format!("bad value in `{line}`: {e}"))?;
                values.push((symbol.trim().to_string(), value));
            } else if let Some(rest) = line.strip_prefix("expect-error:") {
                errors.push(parse_expected_error(rest.trim()));
            } else if let Some(rest) = line.strip_prefix("expect-timeout:") {
                let seconds: f64 = rest.trim().parse().map_err(|e| format!("bad timeout in `{line}`: {e}"))?;
                timeout = Some(seconds);
            } else if let Some(rest) = line.strip_prefix("max-time:") {
                let seconds = rest
                    .trim()
                    .strip_suffix('s')
                    .and_then(|s| s.parse::<f64>().ok())
                    .filter(|s| *s > 0.0);
                max_seconds = Some(seconds.ok_or_else(|| format!("bad `{line}`: needs seconds, as `130s`"))?);
            } else if let Some(rest) = line.strip_prefix("sweep-allowance:") {
                let times = rest
                    .split(" #")
                    .next()
                    .and_then(|times| times.trim().strip_suffix('x'))
                    .and_then(|times| times.parse::<f64>().ok())
                    .filter(|times| *times > 1.0);
                sweep_allowance = Some(times.ok_or_else(|| format!("bad `{line}`: needs a factor over 1, as `2.5x`"))?);
            } else if let Some(rest) = line.strip_prefix("expect-alarm:") {
                alarms = Some(parse_alarms(rest).map_err(|e| format!("bad `{line}`: {e}"))?);
            } else if let Some(rest) = line.strip_prefix("restart-at:") {
                restarts.push(RestartAt::parse(rest).map_err(|e| format!("bad `{line}`: {e}"))?);
            } else if let Some(rest) = line.strip_prefix("keys:") {
                let rest = match rest.trim_start().strip_prefix("at ") {
                    Some(timed) => {
                        let (at, rest) = timed.trim_start().split_once(' ').unwrap_or((timed, ""));
                        key_times.push((keys.len(), seconds(at).map_err(|e| format!("bad `{line}`: {e}"))?));
                        rest
                    }
                    None => rest,
                };
                keys.extend(parse_keys(rest).map_err(|e| format!("bad `{line}`: {e}"))?);
            } else if let Some(rest) = line.strip_prefix("key-gap:") {
                key_gap = Some(seconds(rest.trim()).map_err(|e| format!("bad `{line}`: {e}"))?);
            } else if let Some(rest) = line.strip_prefix("input:") {
                inputs.push(Input::parse(rest).map_err(|e| format!("bad `{line}`: {e}"))?);
            } else if let Some(rest) = line.strip_prefix("expect-lamps:") {
                lamps = Some(parse_lamps(rest).map_err(|e| format!("bad `{line}`: {e}"))?);
            } else if let Some(rest) = line.strip_prefix("expect-lights:") {
                lights = Some(parse_names(&CHANNEL_LIGHTS, rest).map_err(|e| format!("bad `{line}`: {e}"))?);
            } else if let Some(rest) = line.strip_prefix("expect-channel:") {
                channels.push(ChannelBits::parse(rest).map_err(|e| format!("bad `{line}`: {e}"))?);
            } else if let Some(rest) = line.strip_prefix("expect-dsky:") {
                dsky.push(parse_dsky(rest).map_err(|e| format!("bad `{line}`: {e}"))?);
            } else if let Some(rest) = line.strip_prefix("expect-world:") {
                world_end
                    .get_or_insert_default()
                    .parse(rest)
                    .map_err(|e| format!("bad `{line}`: {e}"))?;
            } else if let Some(rest) = line.strip_prefix("world:") {
                world = Some(match world {
                    Some(clauses) => format!("{clauses}, {}", rest.trim()),
                    None => rest.trim().to_string(),
                });
            } else if let Some(rest) = line.strip_prefix("radar:") {
                if radar.is_some() {
                    return Err("one `radar:` line at most".into());
                }
                radar = Some(Radar::parse(rest).map_err(|e| format!("bad `{line}`: {e}"))?);
            } else if let Some(rest) = line.strip_prefix("expect-timing:") {
                for code in rest.split_whitespace() {
                    if !TIMING_NOTES.contains(&code) {
                        return Err(format!("bad `{line}`: only {} may be named", TIMING_NOTES.join(", ")));
                    }
                    timing.push(code.to_string());
                }
            } else if let Some(rest) = line.strip_prefix("pad:") {
                let (name, value) = rest.split_once('=').ok_or_else(|| format!("bad `pad:` line: {line}"))?;
                let (name, value) = (name.trim(), value.trim());
                if name.is_empty() || value.is_empty() {
                    return Err(format!("bad `pad:` line: {line}"));
                }
                if pad.iter().any(|(loaded, _)| loaded == name) {
                    return Err(format!("`{name}` has two `pad:` lines"));
                }
                pad.push((name.to_string(), value.to_string()));
            }
        }

        if alarms.is_some() && values.iter().any(|(s, _)| FAILREG_WORDS.contains(&s.as_str())) {
            return Err("`expect-alarm:` and an `expect:` of a FAILREG word can't go together".into());
        }
        let expectation = match (values.is_empty() && alarms.is_none(), errors.is_empty(), timeout) {
            (false, true, None) => Expectation::Values(values),
            (true, false, None) => Expectation::Errors(errors),
            (true, true, Some(seconds)) => Expectation::Timeout { seconds },
            (true, true, None) => Expectation::Pass,
            _ => {
                return Err(
                    "needs one kind of expectation at most: `expect:` and `expect-alarm:` lines, `expect-error:` lines or `expect-timeout:`".into(),
                );
            }
        };
        if !restarts.is_empty() && !matches!(expectation, Expectation::Values(_) | Expectation::Pass) {
            return Err("`restart-at:` needs a program that runs to `EXIT`, which it must still do".into());
        }
        if !(keys.is_empty() && dsky.is_empty() && inputs.is_empty() && lights.is_none() && channels.is_empty() && pad.is_empty())
            && matches!(expectation, Expectation::Errors(_))
        {
            return Err(
                "`keys:`, `input:`, `pad:`, `expect-dsky:`, `expect-lights:` and `expect-channel:` need a program that runs"
                    .into(),
            );
        }
        let world = world
            .map(|clauses| Lm::parse(&clauses))
            .transpose()
            .map_err(|e| format!("bad `world:`: {e}"))?;
        if (world.is_some() || radar.is_some()) && matches!(expectation, Expectation::Errors(_)) {
            return Err("`world:` and `radar:` need a program that runs".into());
        }
        if world.is_some() && radar.is_some() {
            return Err("a `world:` has its own radar: `radar:` is for a test without one".into());
        }
        if world_end.is_some() && world.is_none() {
            return Err("`expect-world:` needs a `world:`".into());
        }
        if max_seconds.is_some() && !matches!(expectation, Expectation::Values(_) | Expectation::Pass) {
            return Err("`max-time:` needs a program that runs to `EXIT`".into());
        }
        if lamps.is_some() && !matches!(expectation, Expectation::Values(_) | Expectation::Pass) {
            return Err("`expect-lamps:` needs a program that runs to `EXIT`".into());
        }
        let key_gap = key_gap.unwrap_or(dsky::KEY_INTERVAL);
        // PINT4 reads PRO every 120 ms, so it must see the key up between two presses.
        if key_gap < 2.0 * dsky::PRO_HOLD && keys.windows(2).any(|w| w == [Key::Proceed, Key::Proceed]) {
            return Err(format!(
                "`keys:` presses PRO twice in a row, which needs a `key-gap:` of {} s or more",
                2.0 * dsky::PRO_HOLD
            ));
        }
        Ok(Self {
            path: path.to_path_buf(),
            expectation,
            alarms: alarms.unwrap_or_default(),
            restarts,
            keys,
            key_times,
            key_gap,
            inputs,
            lamps,
            lights,
            channels,
            dsky,
            timing,
            world,
            world_end,
            radar,
            pad,
            max_seconds,
            sweep_allowance: sweep_allowance.unwrap_or(1.0),
        })
    }

    /// Whether the program has to run, which needs yaYUL and yaAGC.
    #[must_use]
    pub fn runs(&self) -> bool {
        !matches!(self.expectation, Expectation::Errors(_))
    }

    /// Adds its keys to `script`: from [`dsky::FIRST_KEY`], and each `keys: at T` line's from `T`.
    fn press(&self, script: Script) -> Script {
        let starts = std::iter::once((0, dsky::FIRST_KEY)).chain(self.key_times.iter().copied());
        let ends = self.key_times.iter().map(|&(i, _)| i).chain(std::iter::once(self.keys.len()));
        starts.zip(ends).fold(script, |script, ((from, at), to)| {
            script.keys_from(at, &self.keys[from..to], self.key_gap)
        })
    }

    /// The script that runs it, or `None` if it shouldn't compile.
    #[must_use]
    pub fn script(&self) -> Option<Script> {
        let script = match &self.expectation {
            Expectation::Errors(_) => return None,
            Expectation::Values(values) => values
                .iter()
                .map(|(symbol, _)| symbol.as_str())
                .chain(FAILREG_WORDS)
                .fold(Script::to_exit(), Script::read),
            Expectation::Pass => FAILREG_WORDS.into_iter().fold(Script::to_exit(), Script::read),
            Expectation::Timeout { seconds } => Script::to_exit().max_seconds(*seconds),
        };
        // A program has the test words only if its code names them: one with no test state has
        // no `TESTEND`, and ended without one.
        let script = match &self.expectation {
            Expectation::Values(_) | Expectation::Pass => TEST_END_WORDS.into_iter().fold(script, Script::read_if_defined),
            Expectation::Errors(_) | Expectation::Timeout { .. } => script,
        };
        let script = match self.max_seconds {
            Some(seconds) => script.max_seconds(seconds),
            None => script,
        };
        let script = if self.lamps.is_some() { script.read(LIGHTS) } else { script };
        let script = match &self.world {
            Some(lm) => script.with_world(lm.clone()),
            None => script,
        };
        let script = self.world_end.iter().flat_map(WorldBounds::words).fold(script, Script::read);
        let script = match self.radar {
            Some(radar) => script.with_radar(radar),
            None => script,
        };
        let script = self.inputs.iter().fold(self.press(script), |script, input| {
            script.at(
                When::Cycle(cycles(input.seconds)),
                Action::Inject {
                    channel: input.channel,
                    value: input.value,
                },
            )
        });
        Some(script)
    }

    /// The script for each `restart-at:` line: the normal one, with its GOJAM. `points` are the
    /// compiler's (see [`CompileOutcome::Compiled`]); a point that isn't one of them must be a
    /// label of the runtime, in capitals.
    pub fn restart_scripts(&self, points: &[(String, Vec<String>)]) -> Result<Vec<(RestartAt, Script)>, String> {
        let script = self.script().ok_or("a program that shouldn't compile doesn't restart")?;
        self.restarts
            .iter()
            .map(|restart| {
                let labels = match points.iter().find(|(name, _)| *name == restart.point) {
                    Some((_, labels)) => labels.clone(),
                    None if restart.point.chars().all(|c| c.is_ascii_uppercase() || c.is_ascii_digit()) => {
                        vec![restart.point.clone()]
                    }
                    None => {
                        let known: Vec<&str> = points.iter().map(|(name, _)| name.as_str()).collect();
                        return Err(format!(
                            "`{restart}`: the program has no point {}. It has: {}",
                            restart.point,
                            known.join(", ")
                        ));
                    }
                };
                let when = When::Reached {
                    labels,
                    hit: restart.hit,
                    after: restart.after,
                };
                Ok((restart.clone(), script.clone().at(when, Action::Gojam)))
            })
            .collect()
    }

    /// Checks a run with a `restart-at:`: the GOJAM happened, and the program still did what
    /// its `expect:` lines say.
    pub fn check_restart(&self, restart: &RestartAt, observation: &Observation) -> Result<(), String> {
        if observation.restarts.is_empty() {
            return Err(format!(
                "`{restart}`: there was no GOJAM: the run never reached {} that many times, or ended \
                 before the cycles after it",
                restart.point
            ));
        }
        self.check_run(observation).map_err(|e| format!("`{restart}`: {e}"))
    }

    /// Checks the compile result. Returns the assembly when the program is meant to run.
    pub fn check_compile<'a>(&self, outcome: &'a CompileOutcome) -> Result<Option<&'a str>, String> {
        match (&self.expectation, outcome) {
            (Expectation::Errors(expected), CompileOutcome::Compiled { .. }) => Err(format!(
                "compiled, but should have failed with: {}",
                expected.iter().map(|e| e.text.as_str()).collect::<Vec<_>>().join("; ")
            )),
            (Expectation::Errors(expected), CompileOutcome::Failed { diagnostics, rendered }) => {
                let missing: Vec<String> = expected
                    .iter()
                    .filter(|want| !want.matches(diagnostics, rendered))
                    .map(|want| match want.at {
                        Some((line, col)) => format!("{line}:{col} {}", want.text),
                        None => want.text.clone(),
                    })
                    .collect();
                if !missing.is_empty() {
                    return Err(format!(
                        "didn't fail with the expected errors.\n  missing: {}\n  got:\n{rendered}",
                        missing.join("\n           ")
                    ));
                }
                let named = expected.iter().filter(|want| want.names_a_diagnostic()).count();
                let errors = diagnostics.iter().filter(|d| d.severity == Severity::Error).count();
                if named > 0 && named != errors {
                    return Err(format!(
                        "expected {named} errors, but got {errors}. Add an `expect-error:` line for each.\n  got:\n{rendered}"
                    ));
                }
                self.check_snapshot(rendered).map(|()| None)
            }
            (_, CompileOutcome::Failed { rendered, .. }) => Err(format!("failed to compile:\n{rendered}")),
            (_, CompileOutcome::Compiled { assembly, warnings, .. }) => match warnings {
                Some(rendered) => self.check_snapshot(rendered).map(|()| Some(assembly.as_str())),
                None => Ok(Some(assembly)),
            },
        }
    }

    /// Checks a run against `expect:` or `expect-timeout:`.
    pub fn check_run(&self, observation: &Observation) -> Result<(), String> {
        match &self.expectation {
            Expectation::Errors(_) => unreachable!("programs that shouldn't compile don't run"),
            Expectation::Timeout { seconds } => match observation.exit {
                Some(cycle) => Err(format!("reached EXIT at cycle {cycle}, but shouldn't have within {seconds}s")),
                None if observation.cycles >= cycles(*seconds) => Ok(()),
                None => Err(format!("stopped at cycle {} without reaching EXIT", observation.cycles)),
            },
            Expectation::Values(expected) => self.check_values(expected, observation),
            Expectation::Pass => self.check_values(&[], observation),
        }?;
        self.check_lamps(observation)?;
        self.check_lights(observation)?;
        self.check_channels(observation)?;
        if let Some(bounds) = &self.world_end {
            bounds.check(observation)?;
        }
        self.check_dsky(observation)
    }

    /// Checks the `expect-channel:` lines against each channel's last write.
    fn check_channels(&self, observation: &Observation) -> Result<(), String> {
        let mismatches: Vec<String> = self
            .channels
            .iter()
            .filter_map(|want| {
                let got = observation.writes_to(want.channel).last().map_or(0, |write| write.value);
                (got & want.mask != want.value).then(|| {
                    format!(
                        "channel {:03o} was last written {got:05o}: under {:05o} that's {:05o}, expected {:05o}",
                        want.channel,
                        want.mask,
                        got & want.mask,
                        want.value
                    )
                })
            })
            .collect();
        if mismatches.is_empty() {
            Ok(())
        } else {
            Err(mismatches.join("\n  "))
        }
    }

    /// Checks the `expect-lamps:` line against the lights word at `EXIT`, sent to the DSKY or not.
    fn check_lamps(&self, observation: &Observation) -> Result<(), String> {
        let Some(want) = self.lamps else { return Ok(()) };
        let got = observation.value(LIGHTS).ok_or("the lights word wasn't read")?.bits() & 0o3777;
        if got == want {
            Ok(())
        } else {
            Err(format!(
                "the lamps lit are {}, expected {}",
                lamp_names(got),
                lamp_names(want)
            ))
        }
    }

    /// Checks the `expect-lights:` line against the last write to channel 011.
    fn check_lights(&self, observation: &Observation) -> Result<(), String> {
        let Some(want) = self.lights else { return Ok(()) };
        let mask = CHANNEL_LIGHTS.iter().fold(0, |bits, (_, bit)| bits | bit);
        let got = observation.writes_to(0o11).last().map_or(0, |write| write.value & mask);
        if got == want {
            Ok(())
        } else {
            Err(format!(
                "channel 011 lights {}, expected {}",
                names(&CHANNEL_LIGHTS, got),
                names(&CHANNEL_LIGHTS, want)
            ))
        }
    }

    /// Checks the `expect-dsky:` lines against what the DSKY shows at the end of the run.
    fn check_dsky(&self, observation: &Observation) -> Result<(), String> {
        let display = observation.display();
        let mismatches: Vec<String> = self
            .dsky
            .iter()
            .filter_map(|(field, want)| {
                let got = display.field(*field);
                (got != *want).then(|| format!("the DSKY's {field:?} shows {got}, expected {want}"))
            })
            .collect();
        if mismatches.is_empty() {
            Ok(())
        } else {
            Err(format!("{}\n  the DSKY: {display}", mismatches.join("\n  ")))
        }
    }

    /// Checks a run to `EXIT`: how it ended, the `expect:` lines, and `FAILREG` against
    /// `expect-alarm:`.
    fn check_values(&self, expected: &[(String, i16)], observation: &Observation) -> Result<(), String> {
        if observation.exit.is_none() {
            let why = observation.why_no_exit().map_or(String::new(), |why| format!(": {why}"));
            return Err(format!("didn't reach EXIT in {} cycles{why}", observation.cycles));
        }
        let end = observation.test_end()?;
        if let Some(fail @ TestEnd::Fail { .. }) = end {
            return Err(format!("ended in `goto {fail}`"));
        }
        if self.expectation == Expectation::Pass && end != Some(TestEnd::Pass) {
            return Err("ended without `goto $tests::pass`, and has no `expect:` lines".into());
        }
        let mismatches: Vec<String> = expected
            .iter()
            .filter_map(|(symbol, want)| match observation.value(symbol) {
                Some(got) if got.as_i16() == *want => None,
                Some(got) => Some(format!("{symbol} = {got}, expected {want}")),
                None => Some(format!("{symbol} wasn't read")),
            })
            .chain(
                FAILREG_WORDS
                    .iter()
                    .zip(self.alarms)
                    .filter(|(word, _)| !expected.iter().any(|(s, _)| s == *word))
                    .filter_map(|(&symbol, want)| match observation.value(symbol) {
                        Some(got) if got.bits() == want => None,
                        Some(got) => Some(format!("{symbol} = {:05o}, expected {want:05o}", got.bits())),
                        None => Some(format!("{symbol} wasn't read")),
                    }),
            )
            .collect();
        if mismatches.is_empty() {
            Ok(())
        } else {
            Err(mismatches.join("\n  "))
        }
    }

    #[must_use]
    pub fn snapshot_path(&self) -> PathBuf {
        self.path.with_extension("stderr")
    }

    fn check_snapshot(&self, rendered: &str) -> Result<(), String> {
        let path = self.snapshot_path();
        if std::env::var_os(BLESS_ENV).is_some_and(|v| v == "1") {
            return std::fs::write(&path, rendered).map_err(|e| format!("writing {}: {e}", path.display()));
        }
        match std::fs::read_to_string(&path) {
            Ok(snapshot) if snapshot == rendered => Ok(()),
            Ok(snapshot) => Err(format!(
                "diagnostics differ from {}.\n--- snapshot\n{snapshot}\n--- now\n{rendered}\n\
                 Run with {BLESS_ENV}=1 to accept the new output.",
                path.display()
            )),
            Err(_) => Err(format!(
                "no snapshot at {}. Run with {BLESS_ENV}=1 to write it.",
                path.display()
            )),
        }
    }
}

impl ExpectedError {
    /// Whether this line stands for one diagnostic, rather than for text such as the summary.
    fn names_a_diagnostic(&self) -> bool {
        self.at.is_some() || self.text.contains("error[")
    }

    fn matches(&self, diagnostics: &[Diagnostic], rendered: &str) -> bool {
        match self.at {
            None => rendered.contains(&self.text),
            Some(at) => diagnostics
                .iter()
                .any(|d| d.severity == Severity::Error && d.at == Some(at) && d.headline().contains(&self.text)),
        }
    }
}

/// `FIELD SHOWS`: `VERB 35`, `R1 +00123`, `R3 blank`. A register shows a sign and five digits,
/// the others two digits; `_` is a blank sign or digit.
fn parse_dsky(text: &str) -> Result<(Field, String), String> {
    let (name, shows) = text.trim().split_once(' ').ok_or("needs a field and what it shows")?;
    let field = Field::parse(name).ok_or_else(|| format!("`{name}` isn't a field: PROG, VERB, NOUN, R1, R2 or R3"))?;
    let register = matches!(field, Field::R1 | Field::R2 | Field::R3);
    let shows = match shows.trim() {
        "blank" if register => "______".to_string(),
        "blank" => "__".to_string(),
        shows => shows.to_string(),
    };
    let digits = |s: &str, n: usize| s.len() == n && s.chars().all(|c| c.is_ascii_digit() || c == '_');
    let valid = if register {
        shows.starts_with(['+', '-', '_']) && digits(&shows[1..], 5)
    } else {
        digits(&shows, 2)
    };
    if !valid {
        return Err(if register {
            format!("{name} shows a sign (+, - or _) and five digits, as +00123")
        } else {
            format!("{name} shows two digits, as 35")
        });
    }
    Ok((field, shows))
}

/// Up to three octal alarm codes, separated by spaces.
fn parse_alarms(text: &str) -> Result<[u16; 3], String> {
    let mut alarms = [0; 3];
    let codes: Vec<&str> = text.split_whitespace().collect();
    if codes.is_empty() || codes.len() > alarms.len() {
        return Err("needs one to three alarm codes".into());
    }
    for (slot, code) in alarms.iter_mut().zip(codes) {
        *slot = u16::from_str_radix(code, 8).map_err(|e| format!("{code}: {e}"))?;
    }
    Ok(alarms)
}

/// `4:12 message`, or just `message`.
fn parse_expected_error(text: &str) -> ExpectedError {
    let located = text.split_once(' ').and_then(|(at, rest)| {
        let (line, col) = at.split_once(':')?;
        Some(((line.parse().ok()?, col.parse().ok()?), rest.trim()))
    });
    match located {
        Some((at, rest)) => ExpectedError {
            at: Some(at),
            text: rest.to_string(),
        },
        None => ExpectedError {
            at: None,
            text: text.to_string(),
        },
    }
}

#[cfg(test)]
mod tests {
    use agc::Word;

    use super::*;

    fn plan(source: &str) -> Result<TestPlan, String> {
        TestPlan::parse(Path::new("t.moon"), source)
    }

    fn error(at: Option<(u32, u32)>, message: &str) -> Diagnostic {
        Diagnostic {
            severity: Severity::Error,
            code: "E0002".to_string(),
            at,
            message: message.to_string(),
        }
    }

    #[test]
    fn parses_headers() {
        let p = plan("// expect: A = 3\n// expect: B = -1\nfn main() {}\n// expect: C = 9\n").unwrap();
        assert_eq!(p.expectation, Expectation::Values(vec![("A".into(), 3), ("B".into(), -1)]));

        let p = plan("// expect-error: 4:12 unexpected `goto`\n// expect-error: Unknown type\n").unwrap();
        assert_eq!(
            p.expectation,
            Expectation::Errors(vec![
                ExpectedError {
                    at: Some((4, 12)),
                    text: "unexpected `goto`".into()
                },
                ExpectedError {
                    at: None,
                    text: "Unknown type".into()
                },
            ])
        );

        let p = plan("// expect-timeout: 2\n").unwrap();
        assert_eq!(p.expectation, Expectation::Timeout { seconds: 2.0 });

        assert!(plan("// expect: A = 1\n// expect-timeout: 2\n").is_err());
        // No header: it must end in `goto $tests::pass`.
        assert_eq!(plan("fn main() {}\n").unwrap().expectation, Expectation::Pass);
        assert!(plan("// restart-at: T3WAKE, hit 1\n").is_ok());
    }

    #[test]
    fn parses_a_radar_line() {
        let p = plan("// radar: range 476, velocity 12288 12289 12290, discretes 20\n").unwrap();
        let radar = p.radar.unwrap();
        assert_eq!(radar.range, Some(476));
        assert_eq!(radar.velocity, [Some(12288), Some(12289), Some(12290)]);
        assert_eq!(radar.discretes, Some(0o20));
        assert_eq!(radar.command(), "radar 12288 12289 12290 476 20");
        assert_eq!(p.script().unwrap().radar, Some(radar));
        assert_eq!(Radar::parse("range 5").unwrap().command(), "radar -1 -1 -1 5");
        assert!(plan("// radar: discretes 1\n").is_err(), "bit 1 isn't the radar's");
        assert!(plan("// radar: velocity 1 2\n").is_err());
        assert!(plan("// radar: range 1\n// radar: range 2\n").is_err());
        assert!(plan("// radar: range 1\n// world: altitude 10m\n").is_err());
        assert!(plan("// radar: range 1\n// expect-error: nope\n").is_err());
    }

    #[test]
    fn parses_world_lines_which_add_up() {
        let p = plan("// world: altitude 100m\n// world: mass 6500kg, disarmed\n").unwrap();
        let lm = p.world.clone().unwrap();
        assert_eq!((lm.altitude, lm.mass, lm.armed), (100.0, 6500.0, false));
        assert_eq!(p.script().unwrap().world, Some(lm));
        assert!(plan("fn main() {}\n").unwrap().world.is_none());
        assert!(plan("// world: altitude high\n").is_err());
        assert!(plan("// world: altitude 100m\n// expect-error: Unknown type\n").is_err());
    }

    #[test]
    fn checks_where_the_world_ends() {
        let p = plan("// world: altitude 100m\n// expect-world: rate -2 .. -1.5 m/s\n// expect-world: altitude 90 .. 95 m\n")
            .unwrap();
        let bounds = p.world_end.clone().unwrap();
        assert_eq!((bounds.rate, bounds.altitude), (Some((-2.0, -1.5)), Some((90.0, 95.0))));
        for bad in [
            "// expect-world: rate -1 .. -2 m/s\n// world: mass 7000kg\n",
            "// expect-world: rate -2 m/s\n// world: mass 7000kg\n",
            "// expect-world: speed 1 .. 2 m/s\n// world: mass 7000kg\n",
            "// expect-world: altitude 1 .. 2 m\n",
        ] {
            assert!(plan(bad).is_err(), "{bad}");
        }
        let mut run = Observation {
            exit: Some(100),
            symbols: FAILREG_WORDS
                .into_iter()
                .chain(TEST_END_WORDS)
                .map(|s| (s.to_string(), Word::from_bits(u16::from(s == TEST_END_WORDS[0]))))
                .collect(),
            ..Observation::default()
        };
        let err = p.check_run(&run).unwrap_err();
        assert!(err.contains("never stepped"), "{err}");
        let frame = |altitude, rate| Frame {
            cycle: 0,
            thrust: 0.0,
            pulses: [0; 3],
            cdus: [0; 3],
            drained: 0,
            jets: 0,
            isolated_requests: 0,
            jet_time: 0.0,
            position: [altitude, 0.0, 0.0],
            velocity: [rate, 0.0, 0.0],
            altitude,
            climb: rate,
            attitude: [[1.0, 0.0, 0.0], [0.0, 1.0, 0.0], [0.0, 0.0, 1.0]],
            rate: [0.0; 3],
            gimbal: [0.0; 2],
            mass: 7000.0,
            volts: 0.0,
            radar: Radar::default(),
            lr: crate::world::Lr::default(),
            needles: [0; 3],
            touchdown: None,
        };
        // The last frame counts.
        run.world = vec![frame(92.0, -1.7), frame(96.0, -1.0)];
        let err = p.check_run(&run).unwrap_err();
        assert!(
            err.contains("altitude at the end is 96.000 m") && err.contains("rate at the end is -1.000 m/s"),
            "{err}"
        );
        run.world.push(frame(92.0, -1.7));
        p.check_run(&run).unwrap();
    }

    #[test]
    fn checks_the_horizontal_speed() {
        let p = plan(
            "// world: gravity central, altitude 100m
// expect-world: horizontal 0 .. 1 m/s
",
        )
        .unwrap();
        assert_eq!(p.world_end.as_ref().unwrap().horizontal, Some((0.0, 1.0)));
        assert!(
            plan(
                "// world: mass 7000kg
// expect-world: horizontal 1 m/s
"
            )
            .is_err()
        );
        let run = |velocity: [f64; 3], climb| Observation {
            exit: Some(100),
            symbols: FAILREG_WORDS
                .into_iter()
                .chain(TEST_END_WORDS)
                .map(|s| (s.to_string(), Word::from_bits(u16::from(s == TEST_END_WORDS[0]))))
                .collect(),
            world: vec![Frame {
                cycle: 0,
                thrust: 0.0,
                pulses: [0; 3],
                cdus: [0; 3],
                drained: 0,
                jets: 0,
                isolated_requests: 0,
                jet_time: 0.0,
                position: [1_737_500.0, 0.0, 0.0],
                velocity,
                altitude: 100.0,
                climb,
                attitude: [[1.0, 0.0, 0.0], [0.0, 1.0, 0.0], [0.0, 0.0, 1.0]],
                rate: [0.0; 3],
                gimbal: [0.0; 2],
                mass: 7000.0,
                volts: 0.0,
                radar: Radar::default(),
                lr: crate::world::Lr::default(),
                needles: [0; 3],
                touchdown: None,
            }],
            ..Observation::default()
        };
        // Along the local up, whichever way it points: the rest of the speed is across it.
        p.check_run(&run([-1.0, 0.0, 0.5], -1.0)).unwrap();
        let err = p.check_run(&run([-1.0, 1.2, 1.6], -1.0)).unwrap_err();
        assert!(err.contains("horizontal speed at the end is 2.000 m/s"), "{err}");
    }

    #[test]
    fn checks_a_hold_and_the_jet_time() {
        let p =
            plan("// world: altitude 100m\n// expect-world: holds 0 0 0 deg within 1 deg from 1s, jet-time 2 .. 4 s\n").unwrap();
        let bounds = p.world_end.as_ref().unwrap();
        assert_eq!(bounds.jet_time, Some((2.0, 4.0)));
        for bad in [
            "// world: mass 7000kg\n// expect-world: holds 0 0 deg within 1 deg from 1s\n",
            "// world: mass 7000kg\n// expect-world: holds 0 0 0 deg within 1 deg\n",
            "// world: mass 7000kg\n// expect-world: jet-time 2 s\n",
        ] {
            assert!(plan(bad).is_err(), "{bad}");
        }
        let (c, s) = (2f64.to_radians().cos(), 2f64.to_radians().sin());
        let frame = |at: f64, tilted: bool, jet_time| Frame {
            cycle: (at * crate::oracle::CYCLES_PER_SECOND) as u64,
            thrust: 0.0,
            pulses: [0; 3],
            cdus: [0; 3],
            drained: 0,
            jets: 0,
            isolated_requests: 0,
            jet_time,
            position: [100.0, 0.0, 0.0],
            velocity: [0.0; 3],
            altitude: 100.0,
            climb: 0.0,
            attitude: if tilted {
                [[c, 0.0, -s], [0.0, 1.0, 0.0], [s, 0.0, c]]
            } else {
                [[1.0, 0.0, 0.0], [0.0, 1.0, 0.0], [0.0, 0.0, 1.0]]
            },
            rate: [0.0; 3],
            gimbal: [0.0; 2],
            mass: 7000.0,
            volts: 0.0,
            radar: Radar::default(),
            lr: crate::world::Lr::default(),
            needles: [0; 3],
            touchdown: None,
        };
        let mut run = Observation {
            exit: Some(100),
            symbols: FAILREG_WORDS
                .into_iter()
                .chain(TEST_END_WORDS)
                .map(|s| (s.to_string(), Word::from_bits(u16::from(s == TEST_END_WORDS[0]))))
                .collect(),
            ..Observation::default()
        };
        // Off by 2 deg before the hold starts counts for nothing.
        run.world = vec![frame(0.5, true, 0.0), frame(1.5, false, 1.0), frame(2.0, false, 3.0)];
        p.check_run(&run).unwrap();
        run.world.push(frame(2.5, false, 5.0));
        let err = p.check_run(&run).unwrap_err();
        assert!(err.contains("jet time at the end is 5.000 s"), "{err}");
        run.world[3] = frame(2.5, true, 3.0);
        let err = p.check_run(&run).unwrap_err();
        assert!(
            err.contains("at 2.50 s the") && err.contains("is 2.00 deg from 0 deg"),
            "{err}"
        );
        run.world = vec![frame(0.5, false, 3.0)];
        let err = p.check_run(&run).unwrap_err();
        assert!(err.contains("no frame from 1 s on"), "{err}");
    }

    #[test]
    fn checks_rates_and_holds_over_stretches_and_isolated_requests() {
        let p = plan(
            "// world: altitude 100m\n// expect-world: turns 2 0 0 deg/s within 0.5 deg/s from 1s to 2s, holds 0 0 0 deg within 1 deg from 3s, isolated-requests 0 .. 0\n",
        )
        .unwrap();
        let bounds = p.world_end.as_ref().unwrap();
        assert_eq!(bounds.holds.len(), 2);
        assert_eq!((bounds.holds[0].turns, bounds.holds[0].to), (true, Some(2.0)));
        assert_eq!(bounds.isolated_requests, Some((0.0, 0.0)));
        for bad in [
            "// world: mass 7000kg\n// expect-world: turns 2 0 0 deg within 1 deg from 1s\n",
            "// world: mass 7000kg\n// expect-world: turns 2 0 0 deg/s within 1 deg/s from 1s to 2\n",
            "// world: mass 7000kg\n// expect-world: isolated-requests 3\n",
        ] {
            assert!(plan(bad).is_err(), "{bad}");
        }
        let frame = |at: f64, rate: f64, isolated_requests| Frame {
            cycle: (at * crate::oracle::CYCLES_PER_SECOND) as u64,
            thrust: 0.0,
            pulses: [0; 3],
            cdus: [0; 3],
            drained: 0,
            jets: 0,
            isolated_requests,
            jet_time: 0.0,
            position: [100.0, 0.0, 0.0],
            velocity: [0.0; 3],
            altitude: 100.0,
            climb: 0.0,
            attitude: [[1.0, 0.0, 0.0], [0.0, 1.0, 0.0], [0.0, 0.0, 1.0]],
            rate: [rate.to_radians(), 0.0, 0.0],
            gimbal: [0.0; 2],
            mass: 7000.0,
            volts: 0.0,
            radar: Radar::default(),
            lr: crate::world::Lr::default(),
            needles: [0; 3],
            touchdown: None,
        };
        let mut run = Observation {
            exit: Some(100),
            symbols: FAILREG_WORDS
                .into_iter()
                .chain(TEST_END_WORDS)
                .map(|s| (s.to_string(), Word::from_bits(u16::from(s == TEST_END_WORDS[0]))))
                .collect(),
            ..Observation::default()
        };
        // Still before 1 s and after 2 s: the turn is only checked between.
        run.world = vec![frame(0.5, 0.0, 0), frame(1.5, 2.3, 0), frame(2.5, 0.0, 0), frame(3.5, 0.0, 0)];
        p.check_run(&run).unwrap();
        run.world[1] = frame(1.5, 1.2, 0);
        let err = p.check_run(&run).unwrap_err();
        assert!(
            err.contains("at 1.50 s the body rate about X is 0.80 deg/s from 2 deg/s"),
            "{err}"
        );
        run.world[1] = frame(1.5, 2.0, 0);
        run.world[3] = frame(3.5, 0.0, 1);
        let err = p.check_run(&run).unwrap_err();
        assert!(
            err.contains("requests for isolated jets at the end is 1, expected 0 .. 0"),
            "{err}"
        );
    }

    #[test]
    fn checks_the_needles() {
        let p = plan("// world: altitude 100m\n// expect-world: needles 0 0 0 deg within 0.3 deg from 1s\n").unwrap();
        assert!(p.world_end.as_ref().unwrap().needles.is_some());
        assert!(plan("// world: mass 7000kg\n// expect-world: needles 0 0 deg within 1 deg from 1s\n").is_err());
        // Tilted 2 deg about the inner gimbal (Y): a Q error of -2 deg, -18.2 pulses.
        let (c, s) = (2f64.to_radians().cos(), 2f64.to_radians().sin());
        let frame = |at: f64, needles| Frame {
            cycle: (at * crate::oracle::CYCLES_PER_SECOND) as u64,
            thrust: 0.0,
            pulses: [0; 3],
            cdus: [0; 3],
            drained: 0,
            jets: 0,
            isolated_requests: 0,
            jet_time: 0.0,
            position: [100.0, 0.0, 0.0],
            velocity: [0.0; 3],
            altitude: 100.0,
            climb: 0.0,
            attitude: [[c, 0.0, -s], [0.0, 1.0, 0.0], [s, 0.0, c]],
            rate: [0.0; 3],
            gimbal: [0.0; 2],
            mass: 7000.0,
            volts: 0.0,
            radar: Radar::default(),
            lr: crate::world::Lr::default(),
            needles,
            touchdown: None,
        };
        let mut run = Observation {
            exit: Some(100),
            symbols: FAILREG_WORDS
                .into_iter()
                .chain(TEST_END_WORDS)
                .map(|s| (s.to_string(), Word::from_bits(u16::from(s == TEST_END_WORDS[0]))))
                .collect(),
            ..Observation::default()
        };
        // Before 1 s the needles may show anything.
        run.world = vec![frame(0.5, [0, 0, 0]), frame(1.5, [0, -18, 0]), frame(2.0, [1, -17, -2])];
        p.check_run(&run).unwrap();
        run.world.push(frame(2.5, [0, 18, 0]));
        let err = p.check_run(&run).unwrap_err();
        assert!(
            err.contains("at 2.50 s the Q needle shows 1.98 deg for an error of -2.00 deg"),
            "{err}"
        );
        // An error past the rope's limit shows as the limit, 42.19 deg.
        let p = plan("// world: altitude 100m\n// expect-world: needles 0 60 0 deg within 0.3 deg from 1s\n").unwrap();
        run.world = vec![frame(1.5, [0, 384, 0])];
        p.check_run(&run).unwrap();
    }

    #[test]
    fn checks_the_touchdown() {
        let p = plan(
            "// world: altitude 10m\n// expect-world: touchdown 5 .. 9 s, touchdown-rate -1 .. -0.2 m/s, touchdown-horizontal 0 .. 0.5 m/s\n",
        )
        .unwrap();
        let bounds = p.world_end.as_ref().unwrap();
        assert_eq!(bounds.touchdown, Some((5.0, 9.0)));
        assert_eq!(bounds.touchdown_rate, Some((-1.0, -0.2)));
        assert_eq!(bounds.touchdown_horizontal, Some((0.0, 0.5)));
        let frame = |touchdown| Frame {
            cycle: 0,
            thrust: 0.0,
            pulses: [0; 3],
            cdus: [0; 3],
            drained: 0,
            jets: 0,
            isolated_requests: 0,
            jet_time: 0.0,
            position: [0.0; 3],
            velocity: [0.0; 3],
            altitude: 0.0,
            climb: 0.0,
            attitude: [[1.0, 0.0, 0.0], [0.0, 1.0, 0.0], [0.0, 0.0, 1.0]],
            rate: [0.0; 3],
            gimbal: [0.0; 2],
            mass: 7000.0,
            volts: 0.0,
            radar: Radar::default(),
            lr: crate::world::Lr::default(),
            needles: [0; 3],
            touchdown,
        };
        let mut run = Observation {
            exit: Some(100),
            symbols: FAILREG_WORDS
                .into_iter()
                .chain(TEST_END_WORDS)
                .map(|s| (s.to_string(), Word::from_bits(u16::from(s == TEST_END_WORDS[0]))))
                .collect(),
            ..Observation::default()
        };
        run.world = vec![frame(None)];
        let err = p.check_run(&run).unwrap_err();
        assert_eq!(err.matches("never touched down").count(), 1, "{err}");
        run.world = vec![frame(Some(world::Touchdown {
            seconds: 7.0,
            climb: -0.6,
            horizontal: 0.1,
        }))];
        p.check_run(&run).unwrap();
        run.world = vec![frame(Some(world::Touchdown {
            seconds: 7.0,
            climb: -1.5,
            horizontal: 0.7,
        }))];
        let err = p.check_run(&run).unwrap_err();
        assert!(
            err.contains("the touchdown's vertical rate is -1.500 m/s, expected -1 .. -0.2 m/s"),
            "{err}"
        );
        assert!(err.contains("the touchdown's horizontal speed is 0.700 m/s"), "{err}");
    }

    #[test]
    fn a_sweep_allowance_is_a_factor_over_1() {
        assert_eq!(plan("").unwrap().sweep_allowance, 1.0);
        assert_eq!(plan("// sweep-allowance: 3.6x # keys wait\n").unwrap().sweep_allowance, 3.6);
        for bad in [
            "// sweep-allowance: 3.6\n",
            "// sweep-allowance: 0.5x\n",
            "// sweep-allowance: x\n",
        ] {
            assert!(plan(bad).is_err(), "{bad}");
        }
    }

    #[test]
    fn a_flight_can_run_longer() {
        let p = plan("// max-time: 130s\n").unwrap();
        assert_eq!(p.max_seconds, Some(130.0));
        assert_eq!(p.script().unwrap().max_cycles, cycles(130.0));
        assert_eq!(plan("").unwrap().script().unwrap().max_cycles, cycles(10.0));
        for bad in [
            "// max-time: 2m\n",
            "// max-time: 0s\n",
            "// max-time: 20s\n// expect-timeout: 2\n",
        ] {
            assert!(plan(bad).is_err(), "{bad}");
        }
    }

    #[test]
    fn checks_the_ropes_estimate_against_the_world() {
        let p = plan(
            "// world: altitude 100m
// expect-world: position A B C m within 5 m, velocity D E F cm/s within 0.5 m/s
",
        )
        .unwrap();
        let bounds = p.world_end.clone().unwrap();
        assert_eq!(
            bounds.position.as_ref().map(|e| (e.words.clone(), e.within)),
            Some((["A", "B", "C"].map(String::from), 5.0))
        );
        let script = format!("{:?}", p.script().unwrap());
        assert!(["\"A\"", "\"F\""].iter().all(|word| script.contains(word)), "{script}");
        for bad in [
            "// world: mass 7000kg
// expect-world: position A B m within 5 m
",
            "// world: mass 7000kg
// expect-world: position A B C cm within 5 m
",
            "// world: mass 7000kg
// expect-world: velocity A B C cm/s within -1 m/s
",
            "// world: mass 7000kg
// expect-world: velocity A B C cm/s
",
        ] {
            assert!(plan(bad).is_err(), "{bad}");
        }
        let frame = Frame {
            cycle: 0,
            thrust: 0.0,
            pulses: [0; 3],
            cdus: [0; 3],
            drained: 0,
            jets: 0,
            isolated_requests: 0,
            position: [92.0, 30.0, -4.0],
            velocity: [-1.5, 2.0, 0.0],
            altitude: 92.0,
            climb: -1.5,
            attitude: [[1.0, 0.0, 0.0], [0.0, 1.0, 0.0], [0.0, 0.0, 1.0]],
            rate: [0.0; 3],
            mass: 7000.0,
            volts: 0.0,
            jet_time: 0.0,
            gimbal: [0.0; 2],
            radar: Radar::default(),
            lr: crate::world::Lr::default(),
            needles: [0; 3],
            touchdown: None,
        };
        let run = |words: [i16; 6]| Observation {
            exit: Some(100),
            symbols: FAILREG_WORDS
                .into_iter()
                .chain(TEST_END_WORDS)
                .map(|s| (s.to_string(), Word::from_bits(u16::from(s == TEST_END_WORDS[0]))))
                .chain(
                    ["A", "B", "C", "D", "E", "F"]
                        .into_iter()
                        .zip(words)
                        .map(|(s, n)| (s.to_string(), Word::from_i16(n).unwrap())),
                )
                .collect(),
            world: vec![frame.clone()],
            ..Observation::default()
        };
        p.check_run(&run([95, 34, -4, -150, 230, 0])).unwrap();
        let err = p.check_run(&run([95, 35, -4, -150, 260, 0])).unwrap_err();
        assert!(
            err.contains("is 5.831 m from the world's (92.00, 30.00, -4.00) at the end")
                && err.contains("is 0.600 m/s from the world's"),
            "{err}"
        );

        // With `from`, the words count from a point: 95 - 100 = -5 m from altitude 100 m.
        let p = plan(
            "// world: altitude 100m
// expect-world: position A B C m from 100 30 -4 m within 5 m
",
        )
        .unwrap();
        assert_eq!(
            p.world_end.as_ref().unwrap().position.as_ref().unwrap().from,
            [100.0, 30.0, -4.0]
        );
        p.check_run(&run([-5, 4, 0, 0, 0, 0])).unwrap();
        let err = p.check_run(&run([-5, 6, 0, 0, 0, 0])).unwrap_err();
        assert!(
            err.contains("(95.00, 36.00, -4.00) is 6.708 m from the world's (92.00, 30.00, -4.00)"),
            "{err}"
        );

        // With `at`, the world between the frames either side of the rope's time.
        let p = plan(
            "// world: altitude 100m
// expect-world: position A B C m within 0.5 m, at T cs
",
        )
        .unwrap();
        let (cycle, later) = (
            cycles(0.5),
            Frame {
                cycle: cycles(1.0),
                position: [90.0, 40.0, -4.0],
                ..frame.clone()
            },
        );
        let run = |words: [i16; 4], world: Vec<Frame>| Observation {
            exit: Some(100),
            symbols: FAILREG_WORDS
                .into_iter()
                .chain(TEST_END_WORDS)
                .map(|s| (s.to_string(), Word::from_bits(u16::from(s == TEST_END_WORDS[0]))))
                .chain(
                    ["A", "B", "C", "T"]
                        .into_iter()
                        .zip(words)
                        .map(|(s, n)| (s.to_string(), Word::from_i16(n).unwrap())),
                )
                .collect(),
            world,
            ..Observation::default()
        };
        let frames = vec![Frame { cycle, ..frame.clone() }, later];
        p.check_run(&run([91, 35, -4, 75], frames.clone())).unwrap();
        let err = p.check_run(&run([92, 30, -4, 75], frames.clone())).unwrap_err();
        assert!(err.contains("from the world's (91.00, 35.00, -4.00) at 0.75 s"), "{err}");
        assert!(
            p.check_run(&run([90, 40, -4, 110], frames.clone()))
                .unwrap_err()
                .contains("ended before")
        );
        // `from` counts the word from a time: 0.25 s and 50 cs.
        let from =
            plan("// world: altitude 100m\n// expect-world: position A B C m within 0.5 m, at T cs from 0.25 s\n").unwrap();
        from.check_run(&run([91, 35, -4, 50], frames)).unwrap();
        assert!(plan("// world: mass 7000kg\n// expect-world: at T\n").is_err());
        assert!(plan("// world: mass 7000kg\n// expect-world: at T cs from 1\n").is_err());
    }

    #[test]
    fn checks_the_trim_gimbal_at_the_end() {
        let p =
            plan("// world: cog 0.02 0.01 m\n// expect-world: trim-pitch 0.1 .. 0.5 deg, trim-roll -0.8 .. -0.3 deg\n").unwrap();
        let bounds = p.world_end.as_ref().unwrap();
        assert_eq!((bounds.trim_pitch, bounds.trim_roll), (Some((0.1, 0.5)), Some((-0.8, -0.3))));
        assert!(plan("// world: mass 7000kg\n// expect-world: trim-yaw 0 .. 1 deg\n").is_err());
        let frame = |pitch: f64, roll: f64| Frame {
            cycle: 1000,
            thrust: 0.0,
            pulses: [0; 3],
            cdus: [0; 3],
            drained: 0,
            jets: 0,
            isolated_requests: 0,
            jet_time: 0.0,
            position: [100.0, 0.0, 0.0],
            velocity: [0.0; 3],
            altitude: 100.0,
            climb: 0.0,
            attitude: [[1.0, 0.0, 0.0], [0.0, 1.0, 0.0], [0.0, 0.0, 1.0]],
            rate: [0.0; 3],
            gimbal: [pitch.to_radians(), roll.to_radians()],
            mass: 7000.0,
            volts: 0.0,
            radar: Radar::default(),
            lr: crate::world::Lr::default(),
            needles: [0; 3],
            touchdown: None,
        };
        let mut run = Observation {
            exit: Some(100),
            symbols: FAILREG_WORDS
                .into_iter()
                .chain(TEST_END_WORDS)
                .map(|s| (s.to_string(), Word::from_bits(u16::from(s == TEST_END_WORDS[0]))))
                .collect(),
            ..Observation::default()
        };
        // Only the last frame counts.
        run.world = vec![frame(0.0, 0.0), frame(0.3, -0.5)];
        p.check_run(&run).unwrap();
        run.world.push(frame(0.3, 0.5));
        let err = p.check_run(&run).unwrap_err();
        assert!(err.contains("trim roll at the end is 0.500 deg"), "{err}");
    }

    #[test]
    fn parses_restart_points() {
        let p = plan(
            "// expect: A = 1\n// restart-at: count.entry, hit 3    # asleep\n\
             // restart-at: T3WAKE, hit 1, after 200 cycles\n",
        )
        .unwrap();
        let at = |point: &str, hit, after| RestartAt {
            point: point.into(),
            hit,
            after,
        };
        assert_eq!(p.restarts, [at("count.entry", 3, 0), at("T3WAKE", 1, 200)]);
        assert!(plan("// expect: A = 1\n// restart-at: count.body\n").is_err());
        assert!(plan("// expect: A = 1\n// restart-at: count.body, hit 0\n").is_err());
        assert!(plan("// expect: A = 1\n// restart-at: count.body, hit 1, after 2\n").is_err());
        assert!(plan("// expect-timeout: 1\n// restart-at: count.body, hit 1\n").is_err());

        // A point is the compiler's, or a runtime label; the GOJAM goes at any of its labels.
        let points = vec![("count.body".to_string(), vec!["L0000001".to_string(), "L0000004".to_string()])];
        let p = plan("// expect: A = 1\n// restart-at: count.body, hit 2\n// restart-at: T3WAKE, hit 1\n").unwrap();
        let scripts = p.restart_scripts(&points).unwrap();
        assert_eq!(
            scripts[0].1.events[0].when,
            When::Reached {
                labels: points[0].1.clone(),
                hit: 2,
                after: 0
            }
        );
        assert!(scripts[0].1.points.contains(&"L0000004".to_string()));
        assert_eq!(scripts[1].1.points.last().map(String::as_str), Some("T3WAKE"));
        let p = plan("// expect: A = 1\n// restart-at: count.entry, hit 1\n").unwrap();
        let err = p.restart_scripts(&points).unwrap_err();
        assert!(err.contains("no point count.entry. It has: count.body"), "{err}");
    }

    #[test]
    fn a_restart_test_needs_its_gojam() {
        let p = plan("// expect: A = 1\n// restart-at: T3WAKE, hit 1\n").unwrap();
        let mut run = Observation {
            exit: Some(100),
            symbols: std::iter::once("A")
                .chain(FAILREG_WORDS)
                .chain(TEST_END_WORDS)
                .map(|s| (s.to_string(), Word::from_bits(u16::from(s == "A"))))
                .collect(),
            ..Observation::default()
        };
        let err = p.check_restart(&p.restarts[0], &run).unwrap_err();
        assert!(err.contains("there was no GOJAM"), "{err}");
        run.restarts.push(crate::oracle::Restart { cycle: 50, alarm: None });
        p.check_restart(&p.restarts[0], &run).unwrap();
    }

    #[test]
    fn keys_and_the_dsky() {
        let p =
            plan("// keys: V35E\n// keys: N16 E\n// expect-dsky: VERB 35\n// expect-dsky: R1 +00123\n// expect-dsky: R3 blank\n")
                .unwrap();
        assert_eq!(p.expectation, Expectation::Pass);
        assert_eq!(p.keys.len(), 8);
        assert_eq!(
            p.dsky,
            [
                (Field::Verb, "35".to_string()),
                (Field::R1, "+00123".to_string()),
                (Field::R3, "______".to_string())
            ]
        );
        // Each key is an inject on channel 015 at its own cycle, 0.2 s apart.
        let script = p.script().unwrap();
        let at: Vec<u64> = script
            .events
            .iter()
            .map(|e| match (e.when.clone(), e.action) {
                (When::Cycle(c), Action::Inject { channel: 0o15, .. }) => c,
                other => panic!("{other:?}"),
            })
            .collect();
        assert_eq!(at[0], cycles(0.1));
        assert_eq!(at[7], cycles(0.1 + 0.2 * 7.0));

        // PRO is channel 032's bit 14, held for 0.15 s; twice in a row needs a wider gap.
        let p = plan("// keys: EP\n").unwrap();
        let events: Vec<(u64, u16, u16)> = p
            .script()
            .unwrap()
            .events
            .iter()
            .map(|e| match (e.when.clone(), e.action) {
                (When::Cycle(c), Action::Inject { channel, value }) => (c, channel, value),
                other => panic!("{other:?}"),
            })
            .collect();
        assert_eq!(
            events,
            [
                (cycles(0.1), 0o15, 0o34),
                (cycles(0.3), 0o32, 0o57777),
                (cycles(0.45), 0o32, 0o77777)
            ]
        );
        assert!(plan("// keys: PP\n").is_err());

        // A `keys: at` line starts its keys at its time; the next line follows on from them.
        let p = plan("// keys: V\n// keys: at 3s EE\n// keys: 1\n").unwrap();
        let at: Vec<u64> = p
            .script()
            .unwrap()
            .events
            .iter()
            .map(|e| match e.when.clone() {
                When::Cycle(c) => c,
                other => panic!("{other:?}"),
            })
            .collect();
        assert_eq!(at, [cycles(0.1), cycles(3.0), cycles(3.2), cycles(3.4)]);
        assert!(plan("// keys: at 3 E\n").is_err());
        assert!(plan("// keys: PP\n// key-gap: 30cs\n").is_ok());

        for bad in [
            "// keys: V3X\n",
            "// expect-dsky: VERB 3\n",
            "// expect-dsky: R1 00123\n",
            "// expect-dsky: R4 +00000\n",
        ] {
            assert!(plan(bad).is_err(), "{bad}");
        }
        assert!(plan("// expect-error: x\n// keys: V35E\n").is_err());

        // The DSKY is checked after the rest of the run.
        let run = Observation {
            exit: Some(100),
            symbols: FAILREG_WORDS
                .into_iter()
                .chain(TEST_END_WORDS)
                .map(|s| (s.to_string(), Word::from_bits(u16::from(s == TEST_END_WORDS[0]))))
                .collect(),
            ..Observation::default()
        };
        let p = plan("// expect-dsky: VERB __\n").unwrap();
        p.check_run(&run).unwrap();
        let err = plan("// expect-dsky: VERB 35\n").unwrap().check_run(&run).unwrap_err();
        assert!(err.contains("the DSKY's Verb shows __, expected 35"), "{err}");
    }

    #[test]
    fn parses_pad_loads() {
        let p = plan("// pad: nav = Nav { at: [1.0m, 0.0m, 0.0m], t: 5cs }\n// pad: k = -2\n").unwrap();
        assert_eq!(
            p.pad,
            [
                ("nav".to_string(), "Nav { at: [1.0m, 0.0m, 0.0m], t: 5cs }".to_string()),
                ("k".to_string(), "-2".to_string())
            ]
        );
        assert!(plan("// pad: k = 1\n// pad: k = 2\n").is_err());
        assert!(plan("// pad: k\n").is_err());
        assert!(plan("// pad: k =\n").is_err());
        assert!(plan("// pad: k = 1\n// expect-error: nope\n").is_err());
    }

    #[test]
    fn parses_inputs() {
        let p = plan("// expect: A = 1\n// input: 50cs 31 67777\n// input: 1.5s 16 00040\n").unwrap();
        assert_eq!(
            p.inputs,
            vec![
                Input {
                    seconds: 0.5,
                    channel: 0o31,
                    value: 0o67777
                },
                Input {
                    seconds: 1.5,
                    channel: 0o16,
                    value: 0o40
                },
            ]
        );
        assert!(plan("// input: 50 31 1\n").is_err());
        assert!(plan("// input: 1s 31\n").is_err());
        assert!(plan("// input: 1s 31 100000\n").is_err());
        assert!(plan("// input: 1s 9 1\n").is_err());
        assert!(plan("// input: 1s 31 1\n// expect-error: x\n").is_err());
    }

    #[test]
    fn checks_channels() {
        let p = plan("// expect-channel: 11 30000 20000\n// expect-channel: 14 10 0\n").unwrap();
        assert_eq!(
            p.channels,
            [
                ChannelBits {
                    channel: 0o11,
                    mask: 0o30000,
                    value: 0o20000
                },
                ChannelBits {
                    channel: 0o14,
                    mask: 0o10,
                    value: 0
                },
            ]
        );
        for bad in [
            "// expect-channel: 11 30000\n",
            "// expect-channel: 11 30000 40000\n",
            "// expect-channel: 9 1 1\n",
            "// expect-channel: 11 1 1\n// expect-error: x\n",
        ] {
            assert!(plan(bad).is_err(), "{bad}");
        }
        // The last write counts, and a channel nothing wrote reads +0.
        let mut run = Observation {
            exit: Some(100),
            symbols: FAILREG_WORDS
                .into_iter()
                .chain(TEST_END_WORDS)
                .map(|s| (s.to_string(), Word::from_bits(u16::from(s == TEST_END_WORDS[0]))))
                .collect(),
            ..Observation::default()
        };
        let write = |cycle, value| crate::oracle::IoWrite {
            cycle,
            channel: 0o11,
            value,
        };
        run.io = vec![write(10, 0o20100), write(20, 0o10100)];
        let err = p.check_run(&run).unwrap_err();
        assert!(err.contains("channel 011 was last written 10100"), "{err}");
        run.io.push(write(30, 0o20000));
        p.check_run(&run).unwrap();
    }

    #[test]
    fn parses_alarms() {
        let p = plan("// expect-alarm: 3005 3001\n").unwrap();
        assert_eq!(p.expectation, Expectation::Values(Vec::new()));
        assert_eq!(p.alarms, [0o3005, 0o3001, 0]);
        let p = plan("// expect: A = 1\n// expect-alarm: 03002\n").unwrap();
        assert_eq!(p.expectation, Expectation::Values(vec![("A".into(), 1)]));
        assert_eq!(p.alarms, [0o3002, 0, 0]);
        assert_eq!(plan("// expect: A = 1\n").unwrap().alarms, [0; 3]);
        assert!(plan("// expect-alarm:\n").is_err());
        assert!(plan("// expect-alarm: 1 2 3 4\n").is_err());
        assert!(plan("// expect-alarm: 9\n").is_err());
        assert!(plan("// expect-alarm: 3001\n// expect-timeout: 2\n").is_err());
    }

    #[test]
    fn a_run_leaves_failreg_as_expected() {
        let observe = |words: [u16; 3]| Observation {
            exit: Some(100),
            symbols: FAILREG_WORDS
                .iter()
                .zip(words)
                .chain(TEST_END_WORDS.iter().zip([0, 0]))
                .map(|(s, w)| (s.to_string(), Word::from_bits(w)))
                .collect(),
            ..Observation::default()
        };
        let quiet = plan("// expect-alarm: 3005\n").unwrap();
        assert_eq!(quiet.check_run(&observe([0o3005, 0, 0])), Ok(()));
        let err = quiet.check_run(&observe([0o3005, 0o3001, 0])).unwrap_err();
        assert!(err.contains("FAILREG1 = 03001, expected 00000"), "{err}");
        // With no `expect-alarm:`, an alarm fails the run.
        let none = plan("// expect: A = 0\n").unwrap();
        let mut o = observe([0o3001, 0, 0]);
        o.symbols.push(("A".into(), Word::from_bits(0)));
        assert!(none.check_run(&o).unwrap_err().contains("FAILREG = 03001"));
        // An `expect:` of a FAILREG word checks that word instead.
        let named = plan("// expect: FAILREG = 63\n").unwrap();
        assert_eq!(named.check_run(&observe([0o77, 0, 0])), Ok(()));
        assert!(plan("// expect: FAILREG = 63\n// expect-alarm: 77\n").is_err());
    }

    #[test]
    fn a_run_must_not_end_in_fail() {
        let observe = |end: Option<TestEnd>| Observation {
            exit: Some(100),
            symbols: FAILREG_WORDS
                .iter()
                .zip([0; 3])
                .chain(TEST_END_WORDS.iter().zip(end.map_or([0, 0], TestEnd::words)))
                .map(|(s, w)| (s.to_string(), Word::from_bits(w)))
                .chain([("A".to_string(), Word::from_bits(1))])
                .collect(),
            ..Observation::default()
        };
        let fail = Some(TestEnd::Fail { code: 3 });
        // With no header it must pass.
        let pass = plan("state main() {}\n").unwrap();
        assert_eq!(pass.check_run(&observe(Some(TestEnd::Pass))), Ok(()));
        let err = pass.check_run(&observe(None)).unwrap_err();
        assert!(err.contains("ended without `goto $tests::pass`"), "{err}");
        let err = pass.check_run(&observe(fail)).unwrap_err();
        assert_eq!(err, "ended in `goto $tests::fail(code: 3)`");
        // With `expect:` lines it may end in done or pass, but fail fails it even when they hold.
        let values = plan("// expect: A = 1\n").unwrap();
        assert_eq!(values.check_run(&observe(None)), Ok(()));
        assert_eq!(values.check_run(&observe(Some(TestEnd::Pass))), Ok(()));
        assert!(values.check_run(&observe(fail)).unwrap_err().contains("code: 3"));
        // A program with no test state has no `TESTEND` to read, and ended without one.
        let mut o = observe(None);
        o.symbols.retain(|(s, _)| !TEST_END_WORDS.contains(&s.as_str()));
        assert_eq!(values.check_run(&o), Ok(()));
        assert!(pass.check_run(&o).unwrap_err().contains("ended without `goto $tests::pass`"));
        o.symbols.push(("TESTEND".to_string(), Word::from_bits(0)));
        assert!(values.check_run(&o).unwrap_err().contains("only one of"));
        // A run that passed but never reached EXIT says why it may not have.
        let o = Observation {
            exit: None,
            ..observe(Some(TestEnd::Pass))
        };
        let err = pass.check_run(&o).unwrap_err();
        assert!(err.contains("went to `$tests::pass`, which ends only its own job"), "{err}");
        assert!(err.contains("`$core::disarm(T)`"), "{err}");
        let err = values
            .check_run(&Observation {
                exit: None,
                ..observe(None)
            })
            .unwrap_err();
        assert!(!err.contains("goto $tests::pass"), "{err}");
    }
    #[test]
    fn a_located_error_must_be_at_its_line_and_column() {
        let p = plan("// expect-error: 4:12 error[E0002]: unexpected\n").unwrap();
        let failed = |at| CompileOutcome::Failed {
            diagnostics: vec![error(at, "unexpected `goto`")],
            rendered: "error[E0002]: unexpected `goto`\n".to_string(),
        };
        assert!(p.check_compile(&failed(Some((4, 13)))).unwrap_err().contains("missing: 4:12"));
        assert!(p.check_compile(&failed(None)).is_err());
    }

    #[test]
    fn an_extra_error_fails() {
        let p = plan("// expect-error: 1:1 error[E0002]: x\n// expect-error: could not compile\n").unwrap();
        let failed = |diagnostics| CompileOutcome::Failed {
            diagnostics,
            rendered: "error[E0002]: x\nerror: could not compile\n".to_string(),
        };
        let one = vec![error(Some((1, 1)), "x")];
        let two = vec![error(Some((1, 1)), "x"), error(Some((2, 1)), "y")];
        assert!(p.check_compile(&failed(one)).unwrap_err().contains("no snapshot"));
        assert!(
            p.check_compile(&failed(two))
                .unwrap_err()
                .contains("expected 1 errors, but got 2")
        );
    }

    #[test]
    fn an_unlocated_error_matches_the_rendered_text() {
        let p = plan("// expect-error: could not compile: 1 error\n").unwrap();
        let failed = |rendered: &str| CompileOutcome::Failed {
            diagnostics: vec![error(Some((1, 1)), "x")],
            rendered: rendered.to_string(),
        };
        assert!(p.check_compile(&failed("error: could not compile: 2 errors\n")).is_err());
    }
}

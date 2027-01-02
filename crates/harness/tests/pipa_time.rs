//! `$pipa::read`'s time against yaAGC: the read's sequence, in hand-written assembly
//! (`tests/agc/pipatime.agc`), placed at known cycles on both sides of TIME1 steps. It pins the
//! stdlib's formula, `at` plus `(scaler - 16) mod 32` scaler counts, to what yaAGC's timers do.

use std::path::Path;

use harness::{Oracle, Script, Toolchain, WorkDir, YaAgc};

const SKIP_AGC_ENV: &str = "MOONSHOT_SKIP_AGC";

/// MCTs a scaler count: the scaler counts at 3200 Hz, an MCT is 11.71875 µs.
const MCT_PER_COUNT: f64 = 80.0 / 3.0;

/// One read after `delay` turns of the wait loop: where it came, in scaler counts from power-up,
/// and the time `read` would report, in scaler counts of the mission clock.
struct Read {
    at_count: f64,
    reported: i64,
    stepped: bool,
}

fn read_after(toolchain: &Toolchain, delay: u32) -> Read {
    let path = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/agc/pipatime.agc");
    let source = std::fs::read_to_string(&path)
        .unwrap()
        .replace("DELAY\t\tDEC\t0", &format!("DELAY\t\tDEC\t{delay}"));
    let mut dir = WorkDir::new(&format!("pipatime-{delay}")).unwrap();
    let rope = toolchain
        .assemble(&source, &dir, "pipatime")
        .unwrap_or_else(|e| panic!("{e:#}\n(files kept in {})", dir.keep().display()));
    let script = ["AT", "ATLO", "AGAIN", "AGAINLO", "SCAL"]
        .into_iter()
        .fold(Script::to_exit().point("READ"), |script, symbol| script.read(symbol));
    let observation = YaAgc::new(toolchain.clone()).run(&rope, &script).unwrap();
    let word = |symbol: &str| i64::from(observation.value(symbol).unwrap().as_i16());
    let at = word("AT") * 16384 + word("ATLO");
    let again = word("AGAIN") * 16384 + word("AGAINLO");
    let read = observation.hits.iter().find(|hit| hit.label == "READ").unwrap().cycle;
    // `read`'s rule: if the clock stepped between its two reads of it, the counters were read
    // just before the step, in the last scaler count of `at`'s cs; otherwise at `at` plus the
    // scaler's counts.
    let reported = if again != at {
        at * 32 + 31
    } else {
        at * 32 + (word("SCAL") - 16).rem_euclid(32)
    };
    Read {
        at_count: read as f64 / MCT_PER_COUNT,
        reported,
        stepped: again != at,
    }
}

/// The mission clock reads k cs at (k - 0.5) cs from power-up (TIME1 steps when the scaler's
/// low five bits reach 020), so `read`'s time, as scaler counts, is the truth plus 16. Within one
/// count, either side of a step and when the step falls between the two reads of the clock.
#[test]
fn a_read_s_time_is_its_cycle_within_a_scaler_count() {
    let toolchain = match Toolchain::locate() {
        Ok(toolchain) => toolchain,
        Err(_) if std::env::var_os(SKIP_AGC_ENV).is_some_and(|v| v == "1") => return,
        Err(e) => panic!("{e:#}\n\nTo skip the tests that need yaAGC, set {SKIP_AGC_ENV}=1."),
    };
    // Every 10 turns across a cs and a half, and every turn where the next step comes.
    let mut delays: Vec<u32> = (0..=420).step_by(10).chain(261..=299).collect();
    delays.sort_unstable();
    delays.dedup();
    let reads: Vec<(u32, Read)> = delays.iter().map(|&delay| (delay, read_after(&toolchain, delay))).collect();
    for (delay, read) in &reads {
        let error = read.reported as f64 - 16.0 - read.at_count;
        assert!(
            error.abs() <= 1.0,
            "delay {delay}: the read came at {:.2} counts, reported {} - 16 (stepped between: {})",
            read.at_count,
            read.reported,
            read.stepped
        );
    }
    assert!(
        reads.iter().any(|(_, read)| read.stepped),
        "no delay put a step between the two reads"
    );
    let steps = reads
        .windows(2)
        .filter(|w| w[0].1.reported / 32 != w[1].1.reported / 32)
        .count();
    assert!(steps >= 1, "no delay crossed a step");
}

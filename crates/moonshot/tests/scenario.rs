//! `moonshot scenario` turns a Luminary099 scenario into one that flies a moonshot program, and
//! the program reads back the pad load it writes (docs/nassp.md, 4). A synthetic scenario stands
//! in for NASSP's, whose data we don't ship: an LM block in Luminary's layout and scales, at the
//! addresses of the Luminary099 listing `scripts/install-agc-tools.sh` keeps. With
//! `MOONSHOT_NASSP_SCENARIO` naming a real one (Apollo 11's PDI T-15m), the same checks run on
//! it too.

use std::{collections::BTreeMap, path::Path, process::Command};

use agc::arith::{Fixed, Scale, Ty, Words};
use harness::{Oracle, Script, Toolchain, WorkDir, YaAgc};
use moonshot::{
    Options, compile_file,
    scenario::{self, Luminary, Memory},
};

const REPO_ROOT: &str = concat!(env!("CARGO_MANIFEST_DIR"), "/../..");

/// What examples/pad_load.moon loads from, as `--pad` gives it.
const MAP: &[(&str, &str)] = &[
    ("REFSMMAT", "refsmmat"),
    ("nav.position", "lm.position"),
    ("nav.velocity", "lm.velocity"),
    ("nav.at", "lm.time"),
    ("site", "site"),
    ("TLAND", "tland"),
];

fn toolchain() -> Option<Toolchain> {
    match Toolchain::locate() {
        Ok(toolchain) => Some(toolchain),
        Err(_) if std::env::var_os("MOONSHOT_SKIP_AGC").is_some_and(|v| v == "1") => None,
        Err(e) => panic!("{e:#}"),
    }
}

fn luminary() -> Luminary {
    let path = Toolchain::luminary_listing().expect("run scripts/install-agc-tools.sh");
    Luminary::from_listing(&std::fs::read_to_string(path).unwrap()).unwrap()
}

/// A Luminary dp: `value` at B`k`, its words with the value's sign.
fn dp(value: f64, k: i16) -> [u16; 2] {
    let units = (value / 2f64.powi(i32::from(k) - 28)).round() as i32;
    match Fixed::from_units(Ty::dp(Scale::new(k)), units).unwrap().words() {
        Words::Double(w) => [w.hi.bits(), w.lo.bits()],
        Words::Single(_) => unreachable!(),
    }
}

/// The same dp with its words' signs mixed, as the AGC's arithmetic often leaves them: the high
/// word one more, the low word 2^14 less.
fn mixed(words: [u16; 2]) -> [u16; 2] {
    let (hi, lo) = (
        agc::Word::from_bits(words[0]).as_i16(),
        agc::Word::from_bits(words[1]).as_i16(),
    );
    assert!(hi >= 0 && lo > 0);
    let word = |v: i16| agc::Word::from_i16(v).unwrap().bits();
    [word(hi + 1), word(lo - (1 << 14))]
}

/// The LM's clock at the scenario's save, and when it lands.
const CLOCK: i32 = 36_874_387;
const TLAND: i32 = CLOCK + 158_415;

/// A scenario with a CSM that flies Luminary's sibling and must stay as it is, and an LM flying
/// Luminary099 about the moon, with its pad quantities and some of everything else a block has.
fn synthetic(luminary: &Luminary) -> String {
    let at = |name: &str| luminary.address(name).unwrap();
    let mut memory: BTreeMap<u16, u16> = BTreeMap::new();
    let mut put = |address: u16, words: &[u16]| {
        for (i, &w) in words.iter().enumerate() {
            memory.insert(address + i as u16, w);
        }
    };
    put(0o5, &[0o4643]); // Z, mid-job
    put(0o24, &[(CLOCK >> 14) as u16, (CLOCK & 0o37777) as u16]); // TIME2, TIME1
    put(0o32, &[0o37617, 0o22732, 0o162]); // CDUX-Z
    put(0o37, &[0o77335]); // PIPAX
    put(0o1000, &[0o12345, 0o54321]); // Luminary's own, dropped
    put(at("FLAGWRD0"), &[0o4234]); // MOONFLAG set
    let rows = [[0.0, 0.0, 1.0], [0.0, 1.0, 0.0], [-1.0 + 2f64.powi(-27), 0.0, 0.0]];
    for (n, v) in rows.iter().flatten().enumerate() {
        put(at("REFSMMAT") + 2 * n as u16, &dp(*v, 1));
    }
    // Position and velocity are each a conic part and a deviation, at the moon's scales.
    let (position, delta) = ([1000.5, -2000.0, 1_737_550.0], [123.5, -0.25, -76.5]);
    let (velocity, nu) = ([0.5, 0.0, -0.01], [0.001, -0.002, 0.0015]);
    for i in 0..3 {
        put(at("RCVLEM") + 2 * i as u16, &dp(position[i] - delta[i], 27));
        put(at("DELTALEM") + 2 * i as u16, &dp(delta[i], 18));
        put(at("VCVLEM") + 2 * i as u16, &dp(velocity[i] - nu[i], 5));
        put(at("NUVLEM") + 2 * i as u16, &dp(nu[i], -1));
    }
    put(at("TETLEM"), &dp(f64::from(CLOCK - 3775), 28));
    for (i, v) in [0.0, 0.0, 1_737_400.0].iter().enumerate() {
        put(at("RLS") + 2 * i as u16, &dp(*v, 27));
    }
    put(at("TLAND"), &mixed(dp(f64::from(TLAND), 28)));
    let emem: String = memory.iter().map(|(a, v)| format!("  EMEM{a:04o} {v:o}\n")).collect();
    format!(
        "BEGIN_SHIPS\n\
         Columbia:ProjectApollo\\Saturn5\n  APOLLONO 11\nAGC_BEGIN\n  STATE 74\n  EMEM0005 4000\n  \
         EMEM1000 7\n  VICHAN007 64\nAGC_END\nEND\n\
         Eagle:ProjectApollo/LEM\n  STATUS Orbiting Moon\n  APOLLONO 11\n\
         DSKY_BEGIN\n  PROG 63\n  STATE 0\nDSKY_END\n\
         AGC_BEGIN\n  ONAME Columbia\n  STATE 74\n  STATE2 3\n{emem}  OCHAN009 8224\n  OCHAN027 32499\n  \
         VICHAN007 64\n  VICHAN009 8224\n  VICHAN024 15565\n  VICHAN027 31475\n  VOC7 64\n  IDXV 5\n  \
         NEXTZ 2467\n  V10CHAN001 2684\n  VINT000 4\n  VINT003 1\n  PROGALARM 0\nAGC_END\n\
         IMU_BEGIN\n  RPX -0.1\nIMU_END\nEND\nEND_SHIPS\n"
    )
}

/// Runs the CLI on `from`, checks the block it writes, then runs examples/pad_load.moon with
/// the block's erasable loaded and checks what it read.
fn convert_and_fly(name: &str, from: &str, toolchain: &Toolchain, luminary: &Luminary) {
    let out = Path::new(env!("CARGO_TARGET_TMPDIR")).join(format!("scenario-{name}"));
    std::fs::create_dir_all(&out).unwrap();
    let (input, output) = (out.join("in.scn"), out.join("out.scn"));
    std::fs::write(&input, from).unwrap();
    let source = Path::new(REPO_ROOT).join("examples/pad_load.moon");
    let mut command = Command::new(env!("CARGO_BIN_EXE_moonshot"));
    command
        .arg("scenario")
        .arg(&source)
        .arg("--from")
        .arg(&input)
        .arg("-o")
        .arg(&output);
    for (part, quantity) in MAP {
        command.arg("--pad").arg(format!("{part}={quantity}"));
    }
    let ran = command.output().unwrap();
    assert!(ran.status.success(), "{}", String::from_utf8_lossy(&ran.stderr));
    let converted = std::fs::read_to_string(&output).unwrap();

    // Only the LM's AGC block and APOLLONO change.
    let (before, after): (Vec<&str>, Vec<&str>) = (from.lines().collect(), converted.lines().collect());
    let lm = |lines: &[&str]| lines.iter().position(|l| l.ends_with(":ProjectApollo/LEM")).unwrap();
    let block = |lines: &[&str]| {
        let begin = lm(lines) + lines[lm(lines)..].iter().position(|l| *l == "AGC_BEGIN").unwrap();
        (begin, begin + lines[begin..].iter().position(|l| *l == "AGC_END").unwrap())
    };
    let ((b0, b1), (a0, a1)) = (block(&before), block(&after));
    let outside = |lines: &[&str], (begin, end): (usize, usize)| -> Vec<String> {
        lines[..begin]
            .iter()
            .chain(&lines[end..])
            .map(|l| {
                l.replace("APOLLONO 11", "APOLLONO ?")
                    .replace("APOLLONO Moonshot", "APOLLONO ?")
            })
            .collect()
    };
    assert_eq!(outside(&before, (b0, b1)), outside(&after, (a0, a1)));
    let apollo_no: Vec<&str> = after.iter().filter(|l| l.contains("APOLLONO")).copied().collect();
    let lm_at = lm(&after);
    for (i, line) in after.iter().enumerate().filter(|(_, l)| l.contains("APOLLONO")) {
        let want = if i > lm_at { "  APOLLONO Moonshot" } else { "  APOLLONO 11" };
        assert_eq!(*line, want, "{apollo_no:?}");
    }

    let lines: BTreeMap<&str, &str> = after[a0 + 1..a1]
        .iter()
        .map(|l| l.trim().split_once(' ').unwrap_or((l.trim(), "")))
        .collect();
    let memory = scenario::lm_memory(&converted).unwrap();
    let old = scenario::lm_memory(from).unwrap();
    assert_eq!(memory[&0o5], 0o4000, "Z is 04000: the program starts as from a GOJAM");
    assert_eq!(lines["NEXTZ"], "2048");
    let state: u32 = lines["STATE"].parse().unwrap();
    let old_state: u32 = before[b0 + 1..b1]
        .iter()
        .find_map(|l| l.trim().strip_prefix("STATE "))
        .unwrap()
        .parse()
        .unwrap();
    // A GOJAM clears ExtraCode, InIsr to DownruptTimeValid, ParityFail and TookBZF to Trap32, and
    // allows interrupts.
    let cleared: u32 = [2, 23]
        .iter()
        .chain(&[4, 5, 6, 7, 8, 9, 10, 11, 12, 13])
        .chain(&[27, 28, 29, 30, 31])
        .map(|b| 1 << b)
        .sum();
    assert_eq!(state, old_state & !cleared | 1 << 3);
    for (key, value) in &lines {
        if key.starts_with("VINT") || ["IDXV", "STATE2", "VOC7"].contains(key) {
            assert_eq!(*value, "0", "{key}");
        }
        for cleared in ["VICHAN007", "VICHAN009", "OCHAN009", "OCHAN010", "OCHAN028", "VICHAN028"] {
            assert_ne!(*key, cleared);
        }
    }
    let chan33: u32 = lines["VICHAN027"].parse().unwrap();
    assert_ne!(chan33 & 0o2000, 0, "a GOJAM sets channel 033's bit 11");
    for (address, value) in &old {
        if (0o24..=0o34).contains(address) || (0o37..=0o41).contains(address) {
            assert_eq!(memory.get(address), Some(value), "counter {address:04o} is kept");
        }
    }

    // Every word is a counter, Z or the program's pad, and every pad word is there.
    let compilation = compile_file(&source, None, Options::default()).unwrap();
    let report = moonshot::report(&compilation).unwrap();
    let map: Vec<(String, String)> = MAP.iter().map(|(a, b)| (a.to_string(), b.to_string())).collect();
    let loaded = scenario::pad_load(&report.pad, &map, luminary, &old).unwrap();
    let pad: Memory = loaded.iter().flat_map(|l| l.words.iter().copied()).collect();
    for (address, value) in &memory {
        let hardware = *address == 0o5 || (0o24..=0o41).contains(address);
        assert!(hardware || pad.get(address) == Some(value), "EMEM{address:04o} {value:o}");
    }
    assert!(pad.iter().all(|(a, v)| memory.get(a) == Some(v)));

    // The program reads its pad back, and the clock the scenario saved.
    let value = |name: &str| loaded.iter().find(|l| l.name == name).unwrap().value;
    let clock = f64::from(i32::from(memory[&0o24]) << 14 | i32::from(memory[&0o25]));
    let tland = value("TLAND");
    let site: Vec<f64> = (0..3).map(|i| value(&format!("site[{i}]"))).collect();
    let row: Vec<f64> = (0..3).map(|j| value(&format!("REFSMMAT[0][{j}]"))).collect();
    let velocity_z = value("nav.velocity[2]") * 100.0; // m/cs to m/s
    let expected = [
        (tland - clock) / 100.0,
        (row[0] * site[0] + row[1] * site[1] + row[2] * site[2]) / 1024.0,
        (velocity_z - 0.5) * 10.0,
    ];

    let assembly = moonshot::assembly(&compilation).unwrap();
    let dir = WorkDir::new(&format!("scenario-{name}")).unwrap();
    let rope = toolchain.assemble(&assembly, &dir, "pad_load").unwrap();
    // The harness starts the AGC itself: load everything but Z.
    let words: Vec<(u16, u16)> = memory.iter().filter(|(a, _)| **a != 0o5).map(|(a, v)| (*a, *v)).collect();
    let script = Script::to_exit().read("TESTW0").read("TESTW1").read("TESTW2").loaded(words);
    let observation = YaAgc::new(toolchain.clone()).run(&rope, &script).unwrap();
    assert!(observation.exit.is_some(), "{:?}", observation.why_no_exit());
    for (i, want) in expected.iter().enumerate() {
        let got = f64::from(observation.value(&format!("TESTW{i}")).unwrap().as_i16());
        eprintln!("{name}: TESTW{i} = {got}, expected {want}");
        // The program truncates and the clock runs on a few cs before it reads it.
        assert!((got - want).abs() <= 1.0, "TESTW{i} = {got}, expected {want} ± 1");
    }
}

#[test]
fn a_luminary_scenario_flies_the_program_with_its_pad() {
    let Some(toolchain) = toolchain() else { return };
    let luminary = luminary();
    convert_and_fly("synthetic", &synthetic(&luminary), &toolchain, &luminary);
}

/// Apollo 11's PDI T-15m, or any Luminary099 scenario with an LM about the moon, from NASSP.
#[test]
fn a_nassp_scenario_flies_the_program_with_its_pad() {
    let Some(path) = std::env::var_os("MOONSHOT_NASSP_SCENARIO") else {
        return;
    };
    let Some(toolchain) = toolchain() else { return };
    let text = std::fs::read_to_string(path).unwrap();
    convert_and_fly("nassp", &text, &toolchain, &luminary());
}

/// The symbols the generator reads, where docs/nassp.md (4.4) says they are.
#[test]
fn luminary_symbols_are_where_the_docs_say() {
    if toolchain().is_none() {
        return;
    }
    let luminary = luminary();
    for (name, address) in [
        ("REFSMMAT", 0o3 * 0o400 + 0o333),
        ("RCVLEM", 0o3 * 0o400 + 0o260),
        ("VCVLEM", 0o3 * 0o400 + 0o266),
        ("DELTALEM", 0o3 * 0o400 + 0o244),
        ("NUVLEM", 0o3 * 0o400 + 0o252),
        ("TETLEM", 0o3 * 0o400 + 0o242),
        ("RLS", 0o4 * 0o400 + 0o22),
        ("TLAND", 0o5 * 0o400),
        ("FLAGWRD0", 0o74),
        ("TIME2", 0o24),
    ] {
        assert_eq!(luminary.address(name).unwrap(), address, "{name}");
    }
}

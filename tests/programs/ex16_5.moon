// Semantics 16.5 in full, as it stands in docs/semantics.md (ex16_5_is_semantics_16_5 checks
// that it's the same code), with the crew's input: V16 N60 from the keys, and eight clicks up of
// the ROD switch on channel 16 from 0.3 s, after ROD_GUIDANCE's start has read the total. The
// test part after it stands in for the landing radar, which the stdlib doesn't have yet (no data
// for two samples, then 0.75 m/s), and ends the run once the display has been sent. At the end:
//   - the first cycle had no radar data, so FAILREG has ALM_RADAR_DATA_BAD, once;
//   - the clicks saturated the command at 1 m/s, and the throttle holds the law's thrust for the
//     0.25 m/s error, 26,800 N: the THRUST counter, which yaAGC drains only in a world, holds
//     2137 pulses (rounded down);
//   - N60 shows the radar's rate, 0.75 m/s, as 24 tenths of ft/s.
// restart/ex16_5.moon sweeps the same program with a restart at every instruction. The load
// check holds ROD_GUIDANCE's start and wakes within its 250 ms deadline.
// keys: V16N60E
// input: 30cs 16 00040
// input: 31cs 16 00000
// input: 33cs 16 00040
// input: 34cs 16 00000
// input: 36cs 16 00040
// input: 37cs 16 00000
// input: 39cs 16 00040
// input: 40cs 16 00000
// input: 42cs 16 00040
// input: 43cs 16 00000
// input: 45cs 16 00040
// input: 46cs 16 00000
// input: 48cs 16 00040
// input: 49cs 16 00000
// input: 51cs 16 00040
// input: 52cs 16 00000
// expect: THRUST = 2137
// expect-alarm: 01520
// expect-dsky: VERB 16
// expect-dsky: NOUN 60
// expect-dsky: R1 blank
// expect-dsky: R2 +00024
// expect-dsky: R3 blank

// P66 holds a commanded descent rate. Each click of the ROD switch changes it by 1 ft/s.
// The throttle is commanded from the error between commanded and measured rate.
// The guidance law is illustrative: the real P66 law has more terms.

type Rate   = sp<B9, m/s>;
type Cmd    = Rate in -10.0m/s .. 1.0m/s;           // the limits on the commanded rate
type Accel  = sp<B4, m/s2>;
type Thrust = sp<B16, N> in 4_500.0N .. 27_000.0N;  // about 10% to 60% of the DPS's ~45,000 N

const CLICK:   sp<B0, m/s> = ~0.3048m/s;     // 1 ft/s; B0 resolves it to about 0.003%
const INV_TAU: sp<B0, Hz>  = ~0.6667Hz;      // 1 / 1.5 s response time: multiply, don't divide
const LUNAR_G: Accel       = ~1.62m/s2;      // illustrative: the real law uses local gravity
const ALM_RADAR_DATA_BAD: int = 0o1520;      // illustrative: the alarm for a cycle with no radar data

var altitude_rate: Option<Rate> = None;    // written by the READ_RADAR task
var lm_mass: sp<B15, kg> = 15_000.0kg;     // written by a mass-estimation job (not shown)

// ── The crew's DSKY (section 9.2's hooks) ───────────────────────────────────

// V16 N60: the altitude rate in R2, in tenths of ft/s, blank when None.
sub noun(number: $dsky::NounNumber) -> bool {
    if number != 60 {
        return $dsky::standard(number: number);
    }
    $dsky::set(register: 1, value: None);
    match altitude_rate {
        Some(v) => { $dsky::set(register: 2, value: Some(saturate((v * 10 / CLICK) as $dsky::Digits))); }
        None => { $dsky::set(register: 2, value: None); }
    }
    $dsky::set(register: 3, value: None);
    return true;
}

// No loads, extended verbs or V37 here: each lights OPR ERR.
sub load(number: $dsky::NounNumber) -> bool { return false; }
sub verb(number: $dsky::VerbNumber) -> bool { return false; }
state change_program (number: $dsky::ProgramNumber) { $dsky::oper_err(); done; }

// ── Interrupt level ─────────────────────────────────────────────────────────

task READ_RADAR (every: 10cs) {
    @budget(15ms)
    sub run() {
        altitude_rate = velocity_z();    // repeatable: the last RADARUPT sample, None if stale
    }
}

// ── The guidance job ────────────────────────────────────────────────────────

// Above the DSKY job's 24, so the crew's display never holds up the throttle.
job ROD_GUIDANCE(priority: 25, deadline: 250ms, on_error: OnError::Restart) {
    state start () {
        goto rod_hold(commanded: -1.0m/s, clicks_seen: $lm::rod_clicks());   // read when it starts
    }
}

state rod_hold (commanded: Cmd, clicks_seen: int) {
    // Apply the switch clicks since the last cycle. The runtime counts them (8.2).
    let clicks = $lm::rod_clicks();           // repeatable: the running total, +1 or −1 per click
    let new_clicks = wrap(clicks - clicks_seen);   // the total may wrap; the difference is small

    // The sum is dp<B14, m/s>. Saturating into Cmd keeps it inside Cmd's range.
    let cmd = saturate((commanded + CLICK * new_clicks) as Cmd);

    // Two words written at interrupt level: the compiler reads them untorn, together.
    var measured: Rate = cmd;                 // no data: zero rate error, hold weight
    match altitude_rate {
        Some(v) => { measured = v; }
        None    => { alarm(ALM_RADAR_DATA_BAD); }
    }

    // a = (cmd − measured) / τ + g;  thrust = mass × a
    let err = saturate(cmd - measured);                         // Rate
    let a   = saturate((err * INV_TAU) as Accel) + LUNAR_G;    // B9 → B4: saturate
    let thr: Thrust = saturate(lm_mass * a);                   // into the throttling range
    $dps::set_thrust(value: thr);             // repeatable: an absolute command (13)

    goto wait(for: 200ms) then goto rod_hold(commanded: cmd, clicks_seen: clicks);
}

// What an abort leaves the engine at (10.2): the author's choice.
job P66_SAFING(priority: 30) {
    state start () {
        $dps::set_thrust(value: 4_500.0N);    // illustrative
        goto $program::select(next: P00);
    }
}

program P66_SAFE(number: 71) { P66_SAFING }

// 15% for counter increments and downlink
program P66(number: 66, abort: P66_SAFE, load_limit: 85, background: 15) { ROD_GUIDANCE, READ_RADAR }

// ── The test ────────────────────────────────────────────────────────────────

// The landing radar, which the stdlib doesn't have yet: no data for the first two samples, then
// a steady 0.75 m/s down.
type Samples = int in 0 .. 2;
var samples: Samples = 0;    // READ_RADAR's, through velocity_z

sub velocity_z() -> Option<Rate> {
    if samples < 2 {
        samples = saturate((samples + 1) as Samples);
        return None;
    }
    return Some(0.75m/s);
}

state main () {
    $core::start(END);
    goto $program::select(next: P66);
}

// In no program: it ends the run after the crew's display has been sent: the monitor's first,
// a display slot after its ENTER at 1.3 s, and a tick (docs/proposals/dsky.md).
job END(priority: 5) {
    state start () {
        goto wait(for: 2800ms) then goto finish;
    }
}

state finish () {
    $core::disarm(READ_RADAR);
    $core::stop(ROD_GUIDANCE);
    goto $tests::pass;
}

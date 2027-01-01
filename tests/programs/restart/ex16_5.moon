// Semantics 16.5 in full, as it stands in docs/semantics.md (ex16_5_is_semantics_16_5 checks that
// it's the same code), swept with a restart at every instruction. ../ex16_5.moon runs it with the
// crew's keys and checks N60 on the display; a restart clears pinball and blanks the display, so
// this one has no keys, only the ROD switch: eight clicks up on channel 16 from 0.08 s, one more
// than saturating the command takes, so a click a restart drops still saturates it (3 cs apart: at
// 2 cs a restart can drop two, and from 0.05 s a restart can put off ROD_GUIDANCE's start, which
// reads the total, past the first). The test part
// after it stands in for the landing radar and adds CHECK, in no program, which watches the
// throttle settle where the law puts it for the 0.25 m/s error (the THRUST counter, which yaAGC
// never counts down, at 2137 pulses) and stay there past rod_hold's next run, then stops P66's
// roots and passes. The radar has data from its first sample, but rod_hold's first cycle comes
// before it, so FAILREG's first code is ALM_RADAR_DATA_BAD, and its second too if a restart reruns
// that cycle: CHECK checks the first and clears both (a third can't come, as each run restarts
// once). The load check's bound on ROD_GUIDANCE's response is over its deadline (semantics 16.5
// says why), and CHECK's polls take P66's load over its limit.
// input: 8cs 16 00040
// input: 9cs 16 00000
// input: 11cs 16 00040
// input: 12cs 16 00000
// input: 14cs 16 00040
// input: 15cs 16 00000
// input: 17cs 16 00040
// input: 18cs 16 00000
// input: 20cs 16 00040
// input: 21cs 16 00000
// input: 23cs 16 00040
// input: 24cs 16 00000
// input: 26cs 16 00040
// input: 27cs 16 00000
// input: 29cs 16 00040
// input: 30cs 16 00000
// expect: THRUST = 2137
// expect-timing: E1006 E1007
// restart-at: ROD_GUIDANCE::rod_hold.body, hit 2    # the command worked out, the thrust set
// restart-at: ROD_GUIDANCE::rod_hold.save, hit 3, after 3 cycles    # mid save: the next cycle
// restart-at: READ_RADAR.run.save, hit 3    # a sample mid save
// restart-at: CHECK.finish.body, hit 1    # the roots stopped, FAILREG not yet cleared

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

job ROD_GUIDANCE(priority: 22, deadline: 150ms, on_error: OnError::Restart) {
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

// The landing radar, which the stdlib doesn't have yet: a steady 0.75 m/s down.
sub velocity_z() -> Option<Rate> {
    return Some(0.75m/s);
}

state main () {
    $core::start(CHECK);
    goto $program::select(next: P66);
}

type Polls = int in 0 .. 20;

sub counter() -> int {
    var t: int = 0;
    @asm(effect: repeatable) CA THRUST;
    @asm(effect: repeatable) TS (t);
    return t;
}

sub first_alarm() -> int {
    var t: int = 0;
    @asm(effect: repeatable) CA FAILREG;
    @asm(effect: repeatable) TS (t);
    return t;
}

job CHECK(priority: 10) {
    state start () {
        goto watch(polls: 0, steady: 0);
    }

    // Every 11 cs: the throttle must reach the law's thrust within 20 polls, then stay there for
    // 2 more, 22 cs, past rod_hold's next run.
    state watch (polls: Polls, steady: Polls) {
        let at_law = counter() == 2137;
        if steady > 0 and not at_law {
            goto $tests::fail(code: 2);
        }
        if steady == 2 {
            goto finish;
        }
        if polls == 20 {
            goto $tests::fail(code: 1);
        }
        var next: Polls = 0;
        if at_law {
            next = saturate((steady + 1) as Polls);
        }
        goto wait(for: 11cs) then goto watch(polls: saturate((polls + 1) as Polls), steady: next);
    }

    state finish () {
        $core::disarm(READ_RADAR);
        $core::stop(ROD_GUIDANCE);
        // 0 only in a rerun, after a run that checked it had cleared it.
        let first = first_alarm();
        if first != ALM_RADAR_DATA_BAD and first != 0 {
            goto $tests::fail(code: 3);
        }
        let zero: dp<B28> = 0;
        @asm(effect: repeatable) DCA (zero);
        @asm(effect: repeatable) DXCH FAILREG;
        goto $tests::pass;
    }
}

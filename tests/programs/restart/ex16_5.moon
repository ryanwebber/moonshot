// semantics.md 16.5, a small P66: ROD_GUIDANCE holds a commanded rate of descent, which the
// crew's ROD clicks move, and commands the throttle from the error against the radar's rate,
// which the task READ_RADAR keeps in an `Option`. Against 16.5 this:
//   - has no noun N60: nouns and the DSKY come in phase 7.
//   - reads the radar, the ROD switch and the throttle through test subs, where 16.5 has
//     `$lr::velocity_z`, `$lm::rod_clicks` and `$dps::set_thrust`: there's no `$lr` yet, and the
//     subs let the sweep click and check the command in erasable (restart/p66_rod.moon and
//     restart/throttle.moon sweep the real `$dps::set_thrust`). `velocity_z` has no data for its
//     first 16 samples, then 0.75 m/s; `rod_clicks`
//     reads a total that the task CREW counts up to 14, one click every 3 cs; `set_thrust` keeps
//     the command in `thrust`, and `safe_thrust`, P66_SAFING's, in `safe`, since a `var` has one
//     writer.
//   - writes the no-data case as a statement `match` on a `var`: a block has no value.
//   - declares ALM_RADAR_DATA_BAD.
//   - runs READ_RADAR every 4 cs and `rod_hold` every 8 cs, not every 10 cs and 200 ms, so the
//     sweep stays short, and adds the job CHECK, which watches the throttle settle and stay through
//     `rod_hold`'s next run, then stops P66's roots and passes.
// The first cycles have no radar data, so each records ALM_RADAR_DATA_BAD: more than three, so
// FAILREG's third code carries the 0o40000 bit. 64 cs of them, so that a restart that holds
// `rod_hold` up a whole run (the tasks catching up first) still leaves four. Then the clicks saturate the command at 1 m/s, and
// the throttle settles where the law puts it for a 0.25 m/s error. Saturating takes 7 clicks after
// `start` reads the total; a restart during start-up delays that read by a few clicks, so CREW
// clicks 14 times.
// expect-alarm: 01520 01520 41520
// restart-at: ROD_GUIDANCE::rod_hold.body, hit 3    # the command worked out, the thrust set
// restart-at: ROD_GUIDANCE::rod_hold.save, hit 4, after 3 cycles    # mid save: the next cycle
// restart-at: READ_RADAR.run.save, hit 7    # a sample mid save
// restart-at: CREW.run.save, hit 4    # a click mid save
// expect-timing: E1006

type Rate   = sp<B9, m/s>;
type Cmd    = Rate in -10.0m/s .. 1.0m/s;
type Accel  = sp<B4, m/s2>;
type Thrust = sp<B16, N> in 4_500.0N .. 27_000.0N;
type Count  = int in 0 .. 35;
type Polls  = int in 0 .. 45;

const CLICK:   sp<B0, m/s> = ~0.3048m/s;
const INV_TAU: sp<B0, Hz>  = ~0.6667Hz;
const LUNAR_G: Accel       = ~1.62m/s2;
const ALM_RADAR_DATA_BAD: int = 0o1520;

var altitude_rate: Option<Rate> = None;    // written by the READ_RADAR task
var lm_mass: sp<B15, kg> = 15_000.0kg;

var samples: Count = 0;           // READ_RADAR's, through velocity_z
var clicks_total: Count = 0;      // CREW's
var thrust: Thrust = 4_500.0N;    // ROD_GUIDANCE's, through set_thrust
var safe: Thrust = 27_000.0N;     // P66_SAFING's, through safe_thrust

sub velocity_z() -> Option<Rate> {
    if samples < 16 {
        samples = saturate((samples + 1) as Count);
        return None;
    }
    return Some(0.75m/s);
}

sub rod_clicks() -> int { return clicks_total; }
sub set_thrust(value: Thrust) { thrust = value; }
sub safe_thrust(value: Thrust) { safe = value; }

task CREW (every: 3cs) {
    sub run() {
        if clicks_total < 14 {
            clicks_total = saturate((clicks_total + 1) as Count);
        }
    }
}

task READ_RADAR (every: 4cs) {
    @budget(15ms)
    sub run() {
        altitude_rate = velocity_z();
    }
}

job ROD_GUIDANCE(priority: 22, deadline: 150ms, on_error: OnError::Restart) {
    state start () {
        goto rod_hold(commanded: -1.0m/s, clicks_seen: rod_clicks());
    }
}

state rod_hold (commanded: Cmd, clicks_seen: int) {
    let clicks = rod_clicks();
    let new_clicks = wrap(clicks - clicks_seen);
    let cmd = saturate((commanded + CLICK * new_clicks) as Cmd);
    var measured: Rate = cmd;
    match altitude_rate {
        Some(v) => { measured = v; }
        None    => { alarm(ALM_RADAR_DATA_BAD); }
    }
    let err = saturate(cmd - measured);
    let a   = saturate((err * INV_TAU) as Accel) + LUNAR_G;
    let thr = saturate((lm_mass * a) as Thrust);
    set_thrust(value: thr);
    goto wait(for: 8cs) then goto rod_hold(commanded: cmd, clicks_seen: clicks);
}

job CHECK(priority: 10) {
    state start () {
        goto watch(polls: 0, steady: 0);
    }
}

// Every 3 cs, from before the radar has data: the throttle must settle where the law puts it,
// within 45 polls, then stay there for 3 more: 9 cs, past `rod_hold`'s next run.
state watch (polls: Polls, steady: Polls) {
    let a = saturate(((1.0m/s - 0.75m/s) * INV_TAU) as Accel) + LUNAR_G;
    let at_law = thrust == saturate((lm_mass * a) as Thrust);
    if steady > 0 and not at_law {
        goto $tests::fail(code: 2);
    }
    if steady == 4 {
        goto finish;
    }
    if polls == 30 {
        goto $tests::fail(code: 1);
    }
    var next: Polls = 0;
    if at_law {
        next = saturate((steady + 1) as Polls);
    }
    goto wait(for: 3cs) then goto watch(polls: saturate((polls + 1) as Polls), steady: next);
}

state finish () {
    $core::disarm(READ_RADAR);
    $core::disarm(CREW);
    $core::stop(ROD_GUIDANCE);
    goto $tests::pass;
}

job P66_SAFING(priority: 30) {
    state start () {
        safe_thrust(value: 4_500.0N);
        goto $program::select(next: P00);
    }
}

program P66_SAFE(number: 71) { P66_SAFING }

program P66(number: 66, abort: P66_SAFE, load_limit: 85, background: 15) { ROD_GUIDANCE, READ_RADAR, CREW, CHECK }

state main () {
    goto $program::select(next: P66);
}

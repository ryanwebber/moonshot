//! The test world: a translational LM outside the rope, coupled to the AGC as NASSP couples them
//! (docs/nassp.md sections 1 and 2), so the rope a test flies here is the one that flies there.
//!
//! The harness runs the AGC a frame at a time, [`FRAME`] MCTs (NASSP at 60 fps), and after each
//! one makes a single `world` exchange with yaAGC (patch 0025):
//!
//! 1. The LM moves over the frame under the thrust the DECA commanded at the end of the last
//!    one, and its PIPAs' whole pulses for the frame go into PIPAX, PIPAY and PIPAZ in one lump,
//!    as NASSP's IMU sends them. The fraction of a pulse waits for the next frame.
//! 2. What the rope drained from THRUST during the frame (`drain on`: the whole counter goes out
//!    as channel 0142 while channel 14 bit 4 is set) reaches the DECA, which adds
//!    [`VOLTS_PER_PULSE`] a pulse to its command, clamped to 0..[`MAX_VOLTS`], and drops it to 0
//!    whenever the engine isn't armed (channel 30 bit 3 set: the discrete is inverted).
//!
//! So a throttle command acts on the frame after the one it was written in, and its pulses show
//! in the PIPAs at that frame's end, as in NASSP, where the DPS and DECA step after the IMU.
//!
//! The model is a point mass in the stable member's axes, over a flat Moon: X is up (altitude),
//! Y and Z are horizontal. Lunar gravity pulls along −X. The thrust, along [`Lm::thrust_axis`]
//! (fixed: rotation and jets are 10c5), is the DECA's command at Luminary's own scale, a pulse
//! being 1/BITPERF newtons, so 12 V is 42 966 N; the engine fires while the DECA's latch is on
//! (channel 11 bit 13 latches it on, bit 14 off) and propellant is left. It burns propellant at
//! F/(Isp·g₀), and each frame's velocity change is the rocket equation's. At X = 0 the LM is on
//! the surface: it stops, and the PIPAs then count the ground's push as well. Left out: the
//! DPS's minimum throttle and response lag, PIPA bias and scale errors, the RCS, and the CoG.

use crate::oracle::CYCLES_PER_SECOND;

/// MCTs a frame: 1/60 s, NASSP's AGC burst at 60 fps (`LEMcomputer::agcTimestep`).
pub const FRAME: u64 = 1422;
/// Lunar gravity, m/s².
pub const LUNAR_G: f64 = 1.62;
/// Standard gravity, m/s², for Isp.
const G0: f64 = 9.80665;
/// A PIPA pulse, m/s: Luminary's KPIP for the LM's PIPAs.
pub const PIPA_PULSE: f64 = 0.01;
/// The DECA's thrust command per THRUST pulse, V.
pub const VOLTS_PER_PULSE: f64 = 0.0035;
/// The DECA's command is clamped to this, V.
pub const MAX_VOLTS: f64 = 12.0;
/// Luminary's BITPERF: THRUST pulses a newton.
pub const BITPERF: f64 = 0.079_795_987_2;
/// Channel 11 bits 13 and 14: engine on and engine off.
const ENGINE_ON: u16 = 0o10000;
const ENGINE_OFF: u16 = 0o20000;
/// Channel 30 bit 3: the engine armed discrete, clear when armed.
const NOT_ARMED: u16 = 0o4;
/// Channel 30 as the harness sets it for an armed engine: yaAGC's power-on 037777 with bit 3
/// clear.
pub const ARMED_CHANNEL30: u16 = 0o37777 & !NOT_ARMED;

/// The LM at the start of a run: a test's `// world:` header line.
#[derive(Debug, Clone, PartialEq)]
pub struct Lm {
    /// Altitude, m: stable-member X.
    pub altitude: f64,
    /// Velocity in stable-member axes (X up), m/s.
    pub velocity: [f64; 3],
    /// Total mass, kg.
    pub mass: f64,
    /// Propellant left, kg; `None` for no limit.
    pub propellant: Option<f64>,
    /// The DPS's specific impulse, s.
    pub isp: f64,
    /// The thrust's direction in stable-member axes, a unit vector.
    pub thrust_axis: [f64; 3],
    /// Whether the engine arm switch is on: the harness then clears channel 30 bit 3 at the
    /// start of the run. A test's `input:` lines can change it later.
    pub armed: bool,
}

impl Default for Lm {
    /// Hovering at low gate: 150 m, still, 7 000 kg, thrusting straight up, armed.
    fn default() -> Self {
        Self {
            altitude: 150.0,
            velocity: [0.0; 3],
            mass: 7000.0,
            propellant: None,
            isp: 311.0,
            thrust_axis: [1.0, 0.0, 0.0],
            armed: true,
        }
    }
}

impl Lm {
    /// Reads a `// world:` line: comma-separated clauses, each optional, in any order:
    /// `altitude 150m`, `velocity -1 0 2 m/s` (X up, Y, Z), `mass 7000kg`, `propellant 300kg`,
    /// `isp 311s`, `disarmed`.
    pub fn parse(text: &str) -> Result<Self, String> {
        let mut lm = Self::default();
        for clause in text.split(',').map(str::trim).filter(|clause| !clause.is_empty()) {
            let (key, value) = clause.split_once(' ').unwrap_or((clause, ""));
            let value = value.trim();
            let number = |unit: &str| {
                value
                    .strip_suffix(unit)
                    .and_then(|number| number.trim().parse::<f64>().ok())
                    .ok_or_else(|| format!("world: `{clause}` needs a number in {unit}"))
            };
            match key {
                "altitude" => lm.altitude = number("m")?,
                "mass" => lm.mass = number("kg")?,
                "propellant" => lm.propellant = Some(number("kg")?),
                "isp" => lm.isp = number("s")?,
                "velocity" => {
                    let parts: Vec<f64> = value
                        .strip_suffix("m/s")
                        .map(|numbers| numbers.split_whitespace().filter_map(|n| n.parse().ok()).collect())
                        .unwrap_or_default();
                    lm.velocity = parts
                        .try_into()
                        .map_err(|_| format!("world: `{clause}` needs three numbers in m/s"))?;
                }
                "disarmed" if value.is_empty() => lm.armed = false,
                _ => return Err(format!("world: unknown clause `{clause}`")),
            }
        }
        Ok(lm)
    }
}

/// The world as a run goes: the LM, the DECA and the PIPAs.
#[derive(Debug, Clone)]
pub struct World {
    /// Position, m, stable-member axes: X is the altitude.
    pub position: [f64; 3],
    pub velocity: [f64; 3],
    pub mass: f64,
    pub propellant: Option<f64>,
    /// The DECA's LGC thrust command, V.
    pub volts: f64,
    /// The DECA's engine latch.
    pub engine_on: bool,
    /// Whether the engine arm switch was on at the last exchange.
    pub armed: bool,
    /// PIPA counts not yet sent: each under a pulse.
    remainder: [f64; 3],
    lm: Lm,
    /// The cycle the world was last stepped to.
    cycle: u64,
}

/// One frame, as the world saw it, for the tests.
#[derive(Debug, Clone, PartialEq)]
pub struct Frame {
    /// The cycle the frame ended at, where the pulses went in.
    pub cycle: u64,
    /// The thrust the LM had over the frame, N.
    pub thrust: f64,
    /// The pulses sent into PIPAX, PIPAY and PIPAZ.
    pub pulses: [i32; 3],
    /// What THRUST drained during the frame, signed pulses.
    pub drained: i32,
    /// The state at the frame's end.
    pub position: [f64; 3],
    pub velocity: [f64; 3],
    pub mass: f64,
    /// The DECA's command after the frame's drain, V.
    pub volts: f64,
}

impl World {
    #[must_use]
    pub fn new(lm: &Lm) -> Self {
        Self {
            position: [lm.altitude, 0.0, 0.0],
            velocity: lm.velocity,
            mass: lm.mass,
            propellant: lm.propellant,
            volts: 0.0,
            engine_on: false,
            armed: lm.armed,
            remainder: [0.0; 3],
            lm: lm.clone(),
            cycle: 0,
        }
    }

    /// The thrust the DPS gives now, N.
    #[must_use]
    pub fn thrust(&self) -> f64 {
        let fuelled = self.propellant.is_none_or(|left| left > 0.0);
        if self.engine_on && fuelled {
            self.volts / VOLTS_PER_PULSE / BITPERF
        } else {
            0.0
        }
    }

    /// Moves the LM to `cycle` under the thrust it has, and returns the PIPAs' whole pulses for
    /// the time, with the thrust it had.
    pub fn step(&mut self, cycle: u64) -> ([i32; 3], f64) {
        #[allow(clippy::cast_precision_loss)]
        let dt = cycle.saturating_sub(self.cycle) as f64 / CYCLES_PER_SECOND;
        self.cycle = cycle;
        let thrust = self.thrust();

        // The velocity the thrust gives (the rocket equation: the mass falls as it burns), the
        // specific force the PIPAs measure.
        let mut burn = thrust / (self.lm.isp * G0) * dt;
        if let Some(left) = self.propellant {
            burn = burn.min(left);
            self.propellant = Some(left - burn);
        }
        let dv_thrust = if burn > 0.0 {
            self.lm.isp * G0 * (self.mass / (self.mass - burn)).ln()
        } else {
            0.0
        };
        self.mass -= burn;
        let mut sensed = self.lm.thrust_axis.map(|axis| axis * dv_thrust);

        let mut dv = sensed;
        dv[0] -= LUNAR_G * dt;
        let on_ground = self.position[0] <= 0.0;
        if on_ground && self.velocity[0] + dv[0] <= 0.0 {
            // The ground holds it still, so thrust and ground together cancel gravity.
            sensed = [LUNAR_G * dt, 0.0, 0.0];
            self.velocity = [0.0; 3];
            self.position[0] = 0.0;
        } else {
            for ((position, velocity), dv) in self.position.iter_mut().zip(&mut self.velocity).zip(dv) {
                *position += (*velocity + dv / 2.0) * dt;
                *velocity += dv;
            }
            if self.position[0] < 0.0 {
                // Touchdown within the frame: it stops there.
                self.position[0] = 0.0;
                self.velocity = [0.0; 3];
            }
        }

        let mut pulses = [0; 3];
        for axis in 0..3 {
            let counts = self.remainder[axis] + sensed[axis] / PIPA_PULSE;
            #[allow(clippy::cast_possible_truncation)]
            let whole = counts.trunc() as i32;
            pulses[axis] = whole;
            self.remainder[axis] = counts - f64::from(whole);
        }
        (pulses, thrust)
    }

    /// The DECA takes what THRUST drained, with channels 11 and 30 as they are now.
    pub fn deca(&mut self, drained: i32, channel11: u16, channel30: u16) {
        self.armed = channel30 & NOT_ARMED == 0;
        if channel11 & ENGINE_ON != 0 {
            self.engine_on = true;
        }
        if channel11 & ENGINE_OFF != 0 {
            self.engine_on = false;
        }
        self.volts = if self.armed {
            (self.volts + f64::from(drained) * VOLTS_PER_PULSE).clamp(0.0, MAX_VOLTS)
        } else {
            0.0
        };
    }

    /// A frame's record, after [`Self::step`] and [`Self::deca`].
    #[must_use]
    pub fn frame(&self, pulses: [i32; 3], thrust: f64, drained: i32) -> Frame {
        Frame {
            cycle: self.cycle,
            thrust,
            pulses,
            drained,
            position: self.position,
            velocity: self.velocity,
            mass: self.mass,
            volts: self.volts,
        }
    }
}

/// Reads yaAGC's answer to `world`: `World THRUST T ALTM A CH11 C CH30 C`, counts in decimal
/// and channels in octal. Returns THRUST's drain and the two channels.
pub(crate) fn parse_answer(answer: &str) -> Option<(i32, u16, u16)> {
    let line = answer.lines().find(|line| line.starts_with("World THRUST "))?;
    match line.split_whitespace().collect::<Vec<_>>()[..] {
        ["World", "THRUST", thrust, "ALTM", _, "CH11", ch11, "CH30", ch30] => Some((
            thrust.parse().ok()?,
            u16::from_str_radix(ch11, 8).ok()?,
            u16::from_str_radix(ch30, 8).ok()?,
        )),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn frame_seconds() -> f64 {
        #[allow(clippy::cast_precision_loss)]
        let frame = FRAME as f64;
        frame / CYCLES_PER_SECOND
    }

    #[test]
    fn parses_the_header() {
        let lm = Lm::parse("altitude 152.4m, velocity -1 0 2.5 m/s, mass 7327kg, propellant 300kg, disarmed").unwrap();
        assert_eq!(lm.altitude, 152.4);
        assert_eq!(lm.velocity, [-1.0, 0.0, 2.5]);
        assert_eq!(lm.mass, 7327.0);
        assert_eq!(lm.propellant, Some(300.0));
        assert!(!lm.armed);
        assert_eq!(Lm::parse("").unwrap(), Lm::default());
        assert!(Lm::parse("altitude 150ft").is_err());
        assert!(Lm::parse("velocity 1 2 m/s").is_err());
        assert!(Lm::parse("spin 3").is_err());
    }

    #[test]
    fn reads_the_answer() {
        assert_eq!(
            parse_answer("World THRUST -12 ALTM 0 CH11 10000 CH30 37773\n"),
            Some((-12, 0o10000, 0o37773))
        );
        assert_eq!(parse_answer("Usage: world DX DY DZ\n"), None);
    }

    #[test]
    fn the_deca_sums_pulses_clamps_and_resets_when_disarmed() {
        let mut world = World::new(&Lm::default());
        world.deca(1000, ENGINE_ON, 0);
        assert!((world.volts - 3.5).abs() < 1e-9);
        assert!(world.engine_on);
        world.deca(-2000, 0, 0);
        assert_eq!(world.volts, 0.0, "clamped at 0 V");
        world.deca(4000, 0, 0);
        assert_eq!(world.volts, MAX_VOLTS, "clamped at 12 V");
        world.deca(0, 0, NOT_ARMED);
        assert_eq!(world.volts, 0.0, "reset when the engine isn't armed");
        assert!(!world.armed);
        world.deca(100, ENGINE_OFF, NOT_ARMED);
        assert_eq!(world.volts, 0.0, "and held there");
        assert!(!world.engine_on);
    }

    #[test]
    fn a_pulse_is_a_bitperf_newton() {
        let mut world = World::new(&Lm::default());
        world.deca(3428, ENGINE_ON, 0);
        assert!((world.thrust() - 3428.0 / BITPERF).abs() < 0.1);
        world.deca(0, ENGINE_OFF, 0);
        assert_eq!(world.thrust(), 0.0, "no thrust with the engine off");
    }

    #[test]
    fn free_fall_counts_nothing_and_falls_at_lunar_g() {
        let mut world = World::new(&Lm::default());
        let mut t = 0.0;
        for frame in 1..=60 {
            let (pulses, _) = world.step(frame * FRAME);
            assert_eq!(pulses, [0; 3]);
            t += frame_seconds();
        }
        assert!((world.velocity[0] + LUNAR_G * t).abs() < 1e-9);
        assert!((world.position[0] - (150.0 - LUNAR_G * t * t / 2.0)).abs() < 1e-6);
    }

    #[test]
    fn thrust_counts_the_rocket_equation() {
        let mut world = World::new(&Lm::default());
        world.deca(1000, ENGINE_ON, 0);
        let thrust = world.thrust();
        let frames = 300;
        let total: i32 = (1..=frames).map(|frame| world.step(frame * FRAME).0[0]).sum();
        #[allow(clippy::cast_precision_loss)]
        let seconds = frames as f64 * frame_seconds();
        let burnt = thrust / (311.0 * G0) * seconds;
        assert!((world.mass - (7000.0 - burnt)).abs() < 1e-6);
        let dv = 311.0 * G0 * (7000.0 / (7000.0 - burnt)).ln();
        let expected = (dv / PIPA_PULSE).trunc();
        assert!(
            (f64::from(total) - expected).abs() <= 1.0,
            "{total} pulses, expected {expected}"
        );
        assert!((world.velocity[0] - (dv - LUNAR_G * seconds)).abs() < 1e-6);
    }

    #[test]
    fn the_propellant_runs_out() {
        let lm = Lm {
            propellant: Some(1.0),
            ..Lm::default()
        };
        let mut world = World::new(&lm);
        world.deca(3000, ENGINE_ON, 0);
        for frame in 1..=60 {
            world.step(frame * FRAME);
        }
        assert!((world.mass - 6999.0).abs() < 1e-9);
        assert_eq!(world.thrust(), 0.0);
    }

    #[test]
    fn on_the_ground_the_pipas_count_its_push() {
        let lm = Lm {
            altitude: 0.0,
            ..Lm::default()
        };
        let mut world = World::new(&lm);
        let total: i32 = (1..=60).map(|frame| world.step(frame * FRAME).0[0]).sum();
        let expected = LUNAR_G * 60.0 * frame_seconds() / PIPA_PULSE;
        assert!((f64::from(total) - expected).abs() <= 1.0, "{total}, expected {expected}");
        assert_eq!(world.position[0], 0.0);
        assert_eq!(world.velocity, [0.0; 3]);
    }
}

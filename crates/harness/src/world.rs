//! The test world: an LM outside the rope, coupled to the AGC as NASSP couples them
//! (docs/nassp.md sections 1 and 2), so the rope a test flies here is the one that flies there.
//!
//! The harness runs the AGC a frame at a time, [`FRAME`] MCTs (NASSP at 60 fps), and at the end
//! of each one makes a single exchange with yaAGC (patches 0025, 0029, 0031, 0033 and 0036):
//!
//! 1. The LM moves and turns over the frame to come under the thrust the DECA commands and the
//!    jets the ATCA sampled now, as they stay all frame. Its gimbal angles as they are now go
//!    into CDUX, CDUY and CDUZ as words, and its PIPAs' whole pulses for the frame to come into
//!    PIPAX, PIPAY and PIPAZ, each at the cycle it accrues: an axis counts at a steady rate over
//!    the frame, so its pulses come evenly from the first to the last. NASSP's IMU sends them in
//!    one lump a frame, but then a read sees the velocity up to a frame old, by where in the
//!    frame it falls, and navigation's position drifts by that lag times the Δv, with the code's
//!    layout. The fraction of a pulse waits for the next frame.
//! 2. What the rope drained from THRUST during the frame (`drain on`: the whole counter goes out
//!    as channel 0142 while channel 14 bit 4 is set) reaches the DECA, which adds
//!    [`VOLTS_PER_PULSE`] a pulse to its command, clamped to 0..[`MAX_VOLTS`], and drops it to 0
//!    whenever the engine isn't armed (channel 30 bit 3 set: the discrete is inverted).
//! 3. The ATCA samples the jet channels 5 and 6 as they are at the frame's end ([`JETS`]), and
//!    the DECA the trim gimbal's drive bits in channel 12 ([`TRIM_BITS`]).
//!
//! So a throttle or jet command acts on the frame after the one it was written in, as in NASSP,
//! where the DPS, the ATCA and the DECA step after the IMU. yaAGC answers for the frame at the
//! stop that ends it (`until-cycle N world`), so the world can step the next one before the run
//! goes on.
//!
//! **Translation** is a point mass in the stable member's axes, over a flat Moon: X is up
//! (altitude), Y and Z are horizontal. Lunar gravity pulls along −X. The DPS thrusts along the
//! body's +X, tilted by the trim gimbal (below), at the DECA's command at Luminary's own
//! scale, a pulse being 1/BITPERF newtons, so 12 V is 42 966 N; the engine fires while the
//! DECA's latch is on (channel 11 bit 13 latches it on, bit 14 off) and propellant is left. It
//! burns propellant at F/(Isp·g₀), and each frame's velocity change is the rocket equation's. At
//! X = 0 the LM is on the surface: it stops moving and turning, and the PIPAs then count the
//! ground's push as well. With `gravity central` gravity is instead the Moon's as the rope models
//! it, [`MU`] over the distance squared towards a centre [`MOON_RADIUS`] below X = 0, and the
//! surface is that sphere, so a descent can fly hundreds of kilometres downrange (the landing
//! radar sees the sphere too, as flat below the LM over the beam's few kilometres).
//!
//! **Rotation** is a rigid body with a fixed CoG, under the torque of the 16 RCS jets, which
//! push it as well. Body axes are the LM's: X up the thrust axis, Y right, Z forward. The
//! attitude is the navigation base's to the stable member's, and its gimbal angles are
//! Luminary's: the stable member goes to the navigation base by the inner gimbal angle about Y
//! (CDUY), the middle about Z (CDUZ) and the outer about X (CDUX). A CDU counts 2^15 a
//! revolution, two's complement, as NASSP writes it (`imu.cpp` `DriveGimbal`).
//!
//! The jets are NASSP's (`src_lm/lemsystems.cpp` `AddRCS_LMH`, `src_lm/lmscs.cpp` `ATCA`):
//! 444.82 N each, in four quads at ±66.1 in in Y and Z, on a plane 254 in up the LM, each jet a
//! few inches off its quad's centre. A jet the ATCA sees requested at a frame's end is on from
//! 19 ms after it until 15 ms after the frame it is first seen off, and on for at least 13 ms
//! of request (NASSP's minimum impulse): so one frame's request (about 16.7 ms) is 12.7 ms of
//! thrust, starting 19 ms late. The inertia is NASSP's descent-stage PMI (`src_lm/LEM.cpp`
//! `CalculatePMIandCOG`), m² a kilogram, times the mass; the RCS plane is 1.05 m above the CoG,
//! NASSP's descent-stage CoG with 500 kg of DPS propellant left in a 7 000 kg LM. The CoG may
//! sit off the thrust axis (`cog`) and move as the DPS burns (`cog-shift`), and the trim gimbal
//! start off centre (`gimbal`): the DPS then turns the LM as well, and the RCS must hold against
//! it until the gimbal is trimmed. The gimbal turns at [`GIMBAL_RATE`] while channel 12 drives it,
//! up to [`GIMBAL_LIMIT`], as NASSP's DECA drives it when the PGNS has the engine; its thrust
//! pushes at a pivot 1.49 m below the CoG. NASSP's own CoG is on the thrust axis, so there only
//! the gimbal's angle torques.
//!
//! **PIPAs** count what they sense, thrust and the ground's push, with NASSP's errors if a test
//! gives them (`imu.cpp`, `PIPA_Bias`, `PIPA_ScalePPM`): an axis counts its bias times the time
//! plus (1 − ppm/10⁶) of what it sensed.
//!
//! Left out: the DPS's minimum throttle and response lag, the trim gimbal's power and its ATCA
//! path, gyro drift, RCS propellant, the ATCA's power and its AGS path, and gimbal lock.
//!
//! **Isolated jets**: channel 32 bits 1-8 are the crew's RCS isolation valves, each closing a
//! pair of jets ([`VALVES`]), as Luminary's RCSMON reads them. A bit clear (the discretes are
//! inverted) closes its pair: the ATCA no longer fires it, whatever the rope requests, and the
//! world counts the frames whose request includes a closed jet. The harness sets the valves from
//! the script's inputs on channel 32 at cycles.
//!
//! **The crew's horizontal nulling** (`crew-nulls from 8s`, [`World::crew`]): from then the
//! world flies the RHC as the crew does in P66, leaning the LM against its horizontal velocity
//! with the stick's pitch and roll switches (channel 31 bits 1, 2, 5, 6 and 15), which the
//! harness injects at the frame's end. The script's own RHC inputs win while they have the stick
//! out of detent.
//!
//! The landing radar is NASSP's `LEM_LR` (docs/nassp.md section 2): after each frame the
//! harness sends yaAGC (patch 0028, `radar`) the RNRAD counts the next RADARUPT loads for each
//! LR select, with channel 33's LR discretes, from [`World::radar`]: the range along the
//! range beam down to the surface, the radar's altitude over the cosine of the beam's angle
//! from the vertical, at 1.079 ft a count below 2500 ft (low scale) and 5.395 ft above; the
//! ground velocity along the three velocity beams, offset from 12288 counts; both good from 10
//! to 50 000 ft of range. The beams are fixed to the antenna, which is fixed to the body and
//! turns with it. The antenna starts in position 1 or 2 and moves to 2 at 2.4°/s while channel
//! 12 bit 13 is set; clear, it stays where it is, as NASSP's with the LDG ANT switch in AUTO
//! (the rope can't send it back to 1).
//!
//! The FDAI's error needles are NASSP's (`LEMcomputer::ProcessIMUCDUErrorCount`, docs/nassp.md
//! section 2), counted in yaAGC (patch 0033) and read at each exchange: the CDU command pulses
//! the rope sends out on 0174, 0175 and 0176 (CDUXCMD-CDUZCMD while channel 14 bits 15-13 are
//! set) add up, axis by axis, while channel 12 bit 6 is set and bit 4 (coarse align) clear, and
//! any change of bit 6 zeroes them. A pulse is [`NEEDLE_STEP`]; X shows the P error, Y the Q
//! error and Z the R error, as the rope turns them ([`body_error`]). NASSP draws X as the yaw
//! needle, Y as pitch and Z, negated, as roll, pegged past about 5 deg.

use crate::oracle::CYCLES_PER_SECOND;

/// An FDAI needle pulse, deg: 5 × 2^-14 rev, Luminary's NEEDLER's AK × 0.1 with AK at 180 deg.
pub const NEEDLE_STEP: f64 = 1800.0 / 16384.0;
/// The most pulses NEEDLER commands a needle either way.
pub const NEEDLE_LIMIT: f64 = 384.0;

/// MCTs a frame: 1/60 s, NASSP's AGC burst at 60 fps (`LEMcomputer::agcTimestep`).
pub const FRAME: u64 = 1422;
/// Lunar gravity, m/s².
pub const LUNAR_G: f64 = 1.62;
/// The Moon's gravitational parameter, m³/s², and its radius, m, for `gravity central`: the
/// rope's (Luminary's MUM and RPAD's sphere).
pub const MU: f64 = 4.902_777_9e12;
pub const MOON_RADIUS: f64 = 1_737_400.0;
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
/// CDU counts a revolution.
pub const CDU_COUNTS: f64 = 32768.0;
/// An R-4D jet's thrust, N (NASSP's `MaxThrust`, 100 lbf).
pub const JET_THRUST: f64 = 444.82;
/// The ATCA's delays, s: a requested jet fires this long after the request, and stops this
/// long after it ends; and a request lasts at least [`JET_MINIMUM`].
pub const JET_ON_DELAY: f64 = 0.019;
pub const JET_OFF_DELAY: f64 = 0.015;
pub const JET_MINIMUM: f64 = 0.013;
/// The trim gimbal (NASSP's `DPSGimbalActuator`, `src_lm/lm_dps.cpp`): it turns at 0.2°/s while
/// its drive is on, up to 6° either way, about a pivot on the DPS gimbal plane, 100 in below the
/// RCS plane (`src_lm/lemmesh.cpp`: 154 in against 254 in).
pub const GIMBAL_RATE: f64 = 0.2 * std::f64::consts::PI / 180.0;
pub const GIMBAL_LIMIT: f64 = 6.0 * std::f64::consts::PI / 180.0;
const GIMBAL_BELOW_RCS: f64 = 100.0 * INCH;
/// The crew's horizontal nulling (`crew-nulls`, [`World::crew`]): the tilt from the local
/// vertical they lean the LM to for each m/s across, rad, up to [`CREW_TILT_LIMIT`]; how far the
/// attitude the DAP holds must be from that before they push the stick, and how near they let it
/// go, rad; and the height below which they leave the stick, m.
pub const CREW_GAIN: f64 = 4.0 * std::f64::consts::PI / 180.0;
pub const CREW_TILT_LIMIT: f64 = 5.0 * std::f64::consts::PI / 180.0;
pub const CREW_PUSH: f64 = 1.5 * std::f64::consts::PI / 180.0;
pub const CREW_LET_GO: f64 = 0.3 * std::f64::consts::PI / 180.0;
pub const CREW_FLOOR: f64 = 5.0;
/// Channel 31: the RHC out of detent (bit 15), and its + and − pitch (bits 1, 2) and roll (bits
/// 5, 6) switches, each clear while made.
const RHC_OUT: u16 = 0o40000;
const RHC_PITCH: [u16; 2] = [0o1, 0o2];
const RHC_ROLL: [u16; 2] = [0o20, 0o40];
/// Channel 12 bits 9-12: drive the gimbal for +pitch, -pitch, +roll and -roll vehicle motion
/// (NASSP's DECA, `src_lm/lmscs.cpp`).
pub const TRIM_BITS: [u16; 4] = [0o400, 0o1000, 0o2000, 0o4000];
const INCH: f64 = 0.0254;

/// One RCS jet: where it sits on its quad and which way it pushes, in body axes.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Jet {
    /// Luminary's name: A or B system, quad 1-4, and the way its exhaust goes (U, D, F, A, L, R).
    pub name: &'static str,
    /// Its quad's corner: the signs of its Y and Z.
    quad: [f64; 2],
    /// Its offset from the quad's centre, inches, X Y Z.
    offset: [f64; 3],
    /// The direction of its push.
    pub push: [f64; 3],
}

const fn jet(name: &'static str, quad: [f64; 2], offset: [f64; 3], push: [f64; 3]) -> Jet {
    Jet {
        name,
        quad,
        offset,
        push,
    }
}

/// The 16 jets in channel order: index `n` under 8 is channel 5 bit `n` + 1, and the rest are
/// channel 6 bits 1-8 (docs/nassp.md section 2; NASSP `ATCA::ProcessLGC`). Quad 1 is front
/// left (−Y, +Z), 2 back left, 3 back right, 4 front right. The offsets are NASSP's
/// (`QUADTOTHRUSTER1`-`3`, `RCSOFFSET`).
pub const JETS: [Jet; 16] = [
    jet("B4U", [1.0, 1.0], [4.8, 0.0, 0.0], [-1.0, 0.0, 0.0]),
    jet("A4D", [1.0, 1.0], [-5.3, 0.0, 0.0], [1.0, 0.0, 0.0]),
    jet("A3U", [1.0, -1.0], [4.8, 0.0, 0.0], [-1.0, 0.0, 0.0]),
    jet("B3D", [1.0, -1.0], [-5.3, 0.0, 0.0], [1.0, 0.0, 0.0]),
    jet("B2U", [-1.0, -1.0], [4.8, 0.0, 0.0], [-1.0, 0.0, 0.0]),
    jet("A2D", [-1.0, -1.0], [-5.3, 0.0, 0.0], [1.0, 0.0, 0.0]),
    jet("A1U", [-1.0, 1.0], [4.8, 0.0, 0.0], [-1.0, 0.0, 0.0]),
    jet("B1D", [-1.0, 1.0], [-5.3, 0.0, 0.0], [1.0, 0.0, 0.0]),
    jet("B3A", [1.0, -1.0], [0.0, -4.6, -0.25], [0.0, 0.0, 1.0]),
    jet("B4F", [1.0, 1.0], [0.0, -4.6, 0.25], [0.0, 0.0, -1.0]),
    jet("A1F", [-1.0, 1.0], [0.0, 4.6, 0.25], [0.0, 0.0, -1.0]),
    jet("A2A", [-1.0, -1.0], [0.0, 4.6, -0.25], [0.0, 0.0, 1.0]),
    jet("B2L", [-1.0, -1.0], [0.0, -0.25, 4.6], [0.0, 1.0, 0.0]),
    jet("A3R", [1.0, -1.0], [0.0, 0.25, 4.6], [0.0, -1.0, 0.0]),
    jet("A4R", [1.0, 1.0], [0.0, 0.25, -4.6], [0.0, -1.0, 0.0]),
    jet("B1L", [-1.0, 1.0], [0.0, -0.25, -4.6], [0.0, 1.0, 0.0]),
];

/// The jets each isolation valve closes, channel 32 bits 1-8 in order: one in channel 5 and one
/// in channel 6 (Luminary's 5FAILTAB and 6FAILTAB, RCS_FAILURE_MONITOR.agc).
pub const VALVES: [[&str; 2]; 8] = [
    ["A4D", "A4R"],
    ["A3U", "A3R"],
    ["B4U", "B4F"],
    ["B3D", "B3A"],
    ["B1D", "B1L"],
    ["A1U", "A1F"],
    ["B2U", "B2L"],
    ["A2D", "A2A"],
];

/// The jets channel 32's valves close, as [`JETS`] bits: each of bits 1-8 clear closes
/// [`VALVES`]'s pair.
#[must_use]
pub fn closed_jets(channel32: u16) -> u16 {
    VALVES
        .iter()
        .enumerate()
        .filter(|(n, _)| channel32 & 1 << n == 0)
        .flat_map(|(_, pair)| pair.iter().map(|name| jet_bit(name).expect("a valve's jet is a jet")))
        .fold(0, |closed, bit| closed | bit)
}

/// The bit for a jet in `channel5 | channel6 << 8`, by its name.
#[must_use]
pub fn jet_bit(name: &str) -> Option<u16> {
    JETS.iter().position(|jet| jet.name == name).map(|n| 1 << n)
}

/// NASSP's landing radar: the beams, in degrees, as `LEM_LR::Timestep` builds them.
const LR_ALPHA: f64 = -6.0;
/// The range beam's angle from the antenna's −X axis, toward −Z.
const LR_RANGE_BEAM: f64 = 20.38;
/// The antenna's tilt at position 1 (it is 0 at position 2), and its drive rate, °/s.
const LR_POSITION1: f64 = 24.0;
const LR_DRIVE_RATE: f64 = 2.4;
/// The radar sits this far below the LM's reference point, m.
const LR_BELOW: f64 = 3.0;
const FEET: f64 = 0.3048;
/// Range, ft a count, at low scale (below [`LR_LOW_SCALE_BELOW`] ft) and high.
pub const LR_LOW_SCALE_FT: f64 = 1.079;
pub const LR_HIGH_SCALE_FT: f64 = 5.395;
pub const LR_LOW_SCALE_BELOW: f64 = 2500.0;
/// The velocity counts' zero, and ft/s a count along X (sign reversed), Y and Z.
pub const LR_VELOCITY_ZERO: f64 = 12288.0;
pub const LR_VELOCITY_FPS: [f64; 3] = [-0.643_966, 1.211_975, 0.866_807];
/// Channel 33's LR discretes, as the AGC reads them (inverted: clear means true).
pub const LR_DATA_GOOD: u16 = 0o20;
pub const LR_POSITION_1: u16 = 0o40;
pub const LR_POSITION_2: u16 = 0o100;
pub const LR_VELOCITY_GOOD: u16 = 0o200;
pub const LR_LOW_SCALE: u16 = 0o400;
pub const LR_DISCRETES: u16 = 0o760;
/// Channel 12 bit 13: the LR position command, set for position 2.
const LR_POSITION_COMMAND: u16 = 0o10000;

/// What the landing radar answers: the RNRAD count the next RADARUPT loads for each LR select
/// (`None` leaves RNRAD as it was), and channel 33's LR discretes (bits 5-9, as the AGC reads
/// them; `None` leaves them). Patch 0028's `radar` command, from the world at each frame's end
/// or from a test's `// radar:` line once.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct Radar {
    /// Selects 4, 5 and 6: velocity X, Y and Z.
    pub velocity: [Option<u16>; 3],
    /// Select 7.
    pub range: Option<u16>,
    pub discretes: Option<u16>,
}

impl Radar {
    /// The `radar` command.
    #[must_use]
    pub fn command(&self) -> String {
        let count = |count: Option<u16>| count.map_or(-1, i32::from);
        let mut command = format!(
            "radar {} {} {} {}",
            count(self.velocity[0]),
            count(self.velocity[1]),
            count(self.velocity[2]),
            count(self.range)
        );
        if let Some(bits) = self.discretes {
            command.push_str(&format!(" {:o}", bits & LR_DISCRETES));
        }
        command
    }

    /// Reads a `// radar:` line: comma-separated clauses, each optional: `range N`,
    /// `velocity X Y Z` (counts, decimal), `discretes B` (channel 33 bits 5-9 as the AGC
    /// reads them, octal: 0 is data good, velocity good, position 1 and 2 and low scale).
    pub fn parse(text: &str) -> Result<Self, String> {
        let mut radar = Self::default();
        for clause in text.split(',').map(str::trim).filter(|clause| !clause.is_empty()) {
            let (key, value) = clause.split_once(' ').unwrap_or((clause, ""));
            let bad = || format!("radar: bad clause `{clause}`");
            match key {
                "range" => radar.range = Some(value.trim().parse().map_err(|_| bad())?),
                "velocity" => {
                    let counts: Vec<u16> = value
                        .split_whitespace()
                        .map(str::parse)
                        .collect::<Result<_, _>>()
                        .map_err(|_| bad())?;
                    let counts: [u16; 3] = counts.try_into().map_err(|_| bad())?;
                    radar.velocity = counts.map(Some);
                }
                "discretes" => {
                    let bits = u16::from_str_radix(value.trim(), 8).map_err(|_| bad())?;
                    if bits & !LR_DISCRETES != 0 {
                        return Err(format!("radar: `{clause}` has bits outside 5-9 (0o760)"));
                    }
                    radar.discretes = Some(bits);
                }
                _ => return Err(format!("radar: unknown clause `{clause}`")),
            }
        }
        Ok(radar)
    }
}

/// The LR's antenna position at the start of a run.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Antenna {
    One,
    Two,
}

/// The LM at the start of a run: a test's `// world:` header line.
#[derive(Debug, Clone, PartialEq)]
pub struct Lm {
    /// Altitude, m: stable-member X.
    pub altitude: f64,
    /// Where the LM starts, m, stable-member axes, in place of `altitude` straight up: with
    /// `gravity central`, a start far downrange of a landing site at the origin.
    pub position: Option<[f64; 3]>,
    /// Velocity in stable-member axes (X up), m/s.
    pub velocity: [f64; 3],
    /// Total mass, kg.
    pub mass: f64,
    /// Propellant left, kg; `None` for no limit.
    pub propellant: Option<f64>,
    /// The DPS's specific impulse, s.
    pub isp: f64,
    /// Whether the engine arm switch is on: the harness then clears channel 30 bit 3 at the
    /// start of the run. A test's `input:` lines can change it later.
    pub armed: bool,
    /// The gimbal angles, rad: outer (CDUX), inner (CDUY), middle (CDUZ).
    pub attitude: [f64; 3],
    /// The body rates about X, Y and Z, rad/s.
    pub rate: [f64; 3],
    /// The principal moments of inertia about X, Y and Z, m² a kilogram of mass.
    pub pmi: [f64; 3],
    /// A jet's thrust, N.
    pub jet_thrust: f64,
    /// A quad's distance from the X axis in Y and in Z, m.
    pub quad_arm: f64,
    /// The RCS plane's height above the CoG, m.
    pub rcs_height: f64,
    /// The CoG's offset from the thrust axis in body Y and Z, m.
    pub cog: [f64; 2],
    /// How far the CoG moves in Y and Z for each kilogram of propellant the DPS burns, m.
    pub cog_shift: [f64; 2],
    /// The DPS trim gimbal's angles, rad: pitch (about body Y) and roll (about Z).
    pub gimbal: [f64; 2],
    /// Whether gravity is the Moon's central field rather than [`LUNAR_G`] along −X.
    pub central: bool,
    /// Each PIPA's bias, m/s², and its scale error, parts a million.
    pub pipa_bias: [f64; 3],
    pub pipa_scale: [f64; 3],
    /// Where the landing radar's antenna starts.
    pub antenna: Antenna,
    /// When the crew starts nulling the horizontal velocity with the RHC, s ([`World::crew`]).
    pub crew_nulls: Option<f64>,
}

impl Default for Lm {
    /// Hovering at low gate: 150 m, still, 7 000 kg, level (the gimbals at 0, so body and
    /// stable member agree), thrusting straight up, armed, the LR
    /// antenna in position 2.
    fn default() -> Self {
        Self {
            altitude: 150.0,
            position: None,
            velocity: [0.0; 3],
            mass: 7000.0,
            propellant: None,
            isp: 311.0,
            armed: true,
            attitude: [0.0; 3],
            rate: [0.0; 3],
            // NASSP's descent stage, Orbiter's (x, y, z) taken to the LM's (Y, X, Z).
            pmi: [2.2871, 2.5428, 2.7566],
            jet_thrust: JET_THRUST,
            quad_arm: 66.1 * INCH,
            rcs_height: 1.05,
            cog: [0.0; 2],
            cog_shift: [0.0; 2],
            gimbal: [0.0; 2],
            central: false,
            pipa_bias: [0.0; 3],
            pipa_scale: [0.0; 3],
            antenna: Antenna::Two,
            crew_nulls: None,
        }
    }
}

impl Lm {
    /// Reads a `// world:` line: comma-separated clauses, each optional, in any order:
    /// `altitude 150m`, `position -60000 0 -505000 m` (X up, Y, Z), `velocity -1 0 2 m/s`, `mass 7000kg`, `propellant 300kg`,
    /// `isp 311s`, `disarmed`, `attitude 0 10 0 deg` (CDUX, CDUY, CDUZ), `rate 0 1 0 deg/s`
    /// (body X, Y, Z), `pmi 2.3 2.5 2.8 m2`, `jet 445N`, `quads 1.68m`, `rcs-height 1.05m`,
    /// `cog 0.02 -0.01 m` (the CoG's offset from the thrust axis, body Y and Z), `gimbal 1 -0.5
    /// deg` (the trim gimbal's pitch and roll), `cog-shift 0.1 -0.05 mm/kg` (how far the CoG moves
    /// for each kilogram of propellant burnt), `gravity central`, `pipa-bias 0.4 -0.3 0.5
    /// cm/s2`, `pipa-scale 300 -200 500 ppm`, `antenna 1` (or `2`), `crew-nulls from 8s` (the crew
    /// nulls the horizontal velocity with the RHC from then, [`World::crew`]).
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
            let numbers = |unit: &str| -> Option<Vec<f64>> {
                value
                    .strip_suffix(unit)?
                    .split_whitespace()
                    .map(str::parse)
                    .collect::<Result<_, _>>()
                    .ok()
            };
            let three = |unit: &str| -> Result<[f64; 3], String> {
                numbers(unit)
                    .and_then(|parts| parts.try_into().ok())
                    .ok_or_else(|| format!("world: `{clause}` needs three numbers in {unit}"))
            };
            let two = |unit: &str| -> Result<[f64; 2], String> {
                numbers(unit)
                    .and_then(|parts| parts.try_into().ok())
                    .ok_or_else(|| format!("world: `{clause}` needs two numbers in {unit}"))
            };
            match key {
                "altitude" => lm.altitude = number("m")?,
                "mass" => lm.mass = number("kg")?,
                "propellant" => lm.propellant = Some(number("kg")?),
                "isp" => lm.isp = number("s")?,
                "position" => lm.position = Some(three("m")?),
                "velocity" => lm.velocity = three("m/s")?,
                "disarmed" if value.is_empty() => lm.armed = false,
                "attitude" => lm.attitude = three("deg")?.map(f64::to_radians),
                "rate" => lm.rate = three("deg/s")?.map(f64::to_radians),
                "pmi" => lm.pmi = three("m2")?,
                "jet" => lm.jet_thrust = number("N")?,
                "quads" => lm.quad_arm = number("m")?,
                "rcs-height" => lm.rcs_height = number("m")?,
                "cog" => lm.cog = two("m")?,
                "cog-shift" => lm.cog_shift = two("mm/kg")?.map(|shift| shift / 1000.0),
                "gimbal" => lm.gimbal = two("deg")?.map(f64::to_radians),
                "gravity" if value == "central" => lm.central = true,
                "pipa-bias" => lm.pipa_bias = three("cm/s2")?.map(|bias| bias / 100.0),
                "pipa-scale" => lm.pipa_scale = three("ppm")?,
                "antenna" if value == "1" => lm.antenna = Antenna::One,
                "antenna" if value == "2" => lm.antenna = Antenna::Two,
                "crew-nulls" => {
                    let at = value
                        .strip_prefix("from ")
                        .and_then(|at| at.trim().strip_suffix('s'))
                        .and_then(|at| at.trim().parse::<f64>().ok())
                        .ok_or_else(|| format!("world: `{clause}` needs `from` a time in s"))?;
                    lm.crew_nulls = Some(at);
                }
                _ => return Err(format!("world: unknown clause `{clause}`")),
            }
        }
        Ok(lm)
    }

    /// Where `jet` sits, relative to the CoG, m, body axes.
    #[must_use]
    pub fn jet_position(&self, jet: &Jet) -> [f64; 3] {
        [
            self.rcs_height + jet.offset[0] * INCH,
            jet.quad[0] * self.quad_arm + jet.offset[1] * INCH,
            jet.quad[1] * self.quad_arm + jet.offset[2] * INCH,
        ]
    }

    /// The torque `jet` gives at full thrust, N·m, body axes.
    #[must_use]
    pub fn jet_torque(&self, jet: &Jet) -> [f64; 3] {
        cross(self.jet_position(jet), jet.push.map(|p| p * self.jet_thrust))
    }
}

/// A 3×3 matrix, by rows.
pub type Matrix = [[f64; 3]; 3];

/// The navigation base's axes in stable-member axes (its rows), from the gimbal angles: the
/// frame turned by the inner angle about Y, then the middle about Z, then the outer about X.
#[must_use]
pub fn from_gimbals([outer, inner, middle]: [f64; 3]) -> Matrix {
    let (so, co) = outer.sin_cos();
    let (si, ci) = inner.sin_cos();
    let (sm, cm) = middle.sin_cos();
    let y = [[ci, 0.0, -si], [0.0, 1.0, 0.0], [si, 0.0, ci]];
    let z = [[cm, sm, 0.0], [-sm, cm, 0.0], [0.0, 0.0, 1.0]];
    let x = [[1.0, 0.0, 0.0], [0.0, co, so], [0.0, -so, co]];
    mul(x, mul(z, y))
}

/// The gimbal angles of an attitude ([`from_gimbals`]'s inverse), rad: outer, inner, middle.
#[must_use]
pub fn gimbals(body: &Matrix) -> [f64; 3] {
    let middle = body[0][1].clamp(-1.0, 1.0).asin();
    let inner = (-body[0][2]).atan2(body[0][0]);
    let outer = (-body[2][1]).atan2(body[1][1]);
    [outer, inner, middle]
}

/// The error of `attitude` to the gimbal angles `commanded` (rad) in body axes, P, Q and R, rad:
/// each gimbal's error, commanded less the LM's, within half a turn, turned as Luminary's DAP
/// turns it (`$att::to_body`): p = dx + sin z · dy, q = cos z cos x · dy + sin x · dz and
/// r = −cos z sin x · dy + cos x · dz, at the LM's gimbal angles.
#[must_use]
pub fn body_error(attitude: &Matrix, commanded: [f64; 3]) -> [f64; 3] {
    let now = gimbals(attitude);
    let [x, _, z] = now;
    let [dx, dy, dz] = std::array::from_fn(|i| {
        let turn = std::f64::consts::TAU;
        (commanded[i] - now[i] + turn / 2.0).rem_euclid(turn) - turn / 2.0
    });
    [
        dx + z.sin() * dy,
        z.cos() * x.cos() * dy + x.sin() * dz,
        -z.cos() * x.sin() * dy + x.cos() * dz,
    ]
}

/// A gimbal angle as its CDU's word: 2^15 a revolution, truncated, two's complement.
#[must_use]
pub fn cdu_word(angle: f64) -> u16 {
    let turns = (angle / std::f64::consts::TAU).rem_euclid(1.0);
    #[allow(clippy::cast_possible_truncation, clippy::cast_sign_loss)]
    let counts = (turns * CDU_COUNTS) as u32 % 32768;
    u16::try_from(counts).expect("under 2^15")
}

fn mul(a: Matrix, b: Matrix) -> Matrix {
    std::array::from_fn(|i| std::array::from_fn(|j| (0..3).map(|k| a[i][k] * b[k][j]).sum()))
}

fn apply_transposed(m: &Matrix, v: [f64; 3]) -> [f64; 3] {
    std::array::from_fn(|i| (0..3).map(|k| m[k][i] * v[k]).sum())
}

fn dot(a: [f64; 3], b: [f64; 3]) -> f64 {
    a.iter().zip(&b).map(|(a, b)| a * b).sum()
}

fn cross(a: [f64; 3], b: [f64; 3]) -> [f64; 3] {
    [
        a[1] * b[2] - a[2] * b[1],
        a[2] * b[0] - a[0] * b[2],
        a[0] * b[1] - a[1] * b[0],
    ]
}

/// The attitude after the body turns by `angle` (rad, a rotation vector in body axes).
fn turn(body: &Matrix, angle: [f64; 3]) -> Matrix {
    let theta = angle.iter().map(|a| a * a).sum::<f64>().sqrt();
    if theta == 0.0 {
        return *body;
    }
    let [x, y, z] = angle.map(|a| a / theta);
    let (s, c) = theta.sin_cos();
    let k: Matrix = [[0.0, -z, y], [z, 0.0, -x], [-y, x, 0.0]];
    let k2 = mul(k, k);
    // Rodrigues: the body's axes turn by R in body axes, so the new rows are Rᵀ's times the old.
    let r: Matrix =
        std::array::from_fn(|i| std::array::from_fn(|j| f64::from(u8::from(i == j)) + s * k[i][j] + (1.0 - c) * k2[i][j]));
    let rt: Matrix = std::array::from_fn(|i| std::array::from_fn(|j| r[j][i]));
    orthonormal(mul(rt, *body))
}

/// Gram-Schmidt, so rounding doesn't grow over a run.
fn orthonormal(m: Matrix) -> Matrix {
    let unit = |v: [f64; 3]| {
        let n = v.iter().map(|a| a * a).sum::<f64>().sqrt();
        v.map(|a| a / n)
    };
    let x = unit(m[0]);
    let dot = x.iter().zip(&m[1]).map(|(a, b)| a * b).sum::<f64>();
    let y = unit(std::array::from_fn(|i| m[1][i] - dot * x[i]));
    [x, y, cross(x, y)]
}

/// A jet's firing as the ATCA times it, s since the run began.
#[derive(Debug, Clone, Copy, PartialEq, Default)]
struct Firing {
    start: f64,
    stop: Option<f64>,
}

impl Firing {
    /// The part of `from..to` the jet thrusts in.
    fn overlap(self, from: f64, to: f64) -> f64 {
        let on = self.start + JET_ON_DELAY;
        let off = self.stop.map_or(f64::INFINITY, |stop| stop + JET_OFF_DELAY);
        (to.min(off) - from.max(on)).max(0.0)
    }
}

/// The world as a run goes: the LM, the DECA, the ATCA and the IMU.
#[derive(Debug, Clone)]
pub struct World {
    /// Position, m, stable-member axes: X is the altitude.
    pub position: [f64; 3],
    pub velocity: [f64; 3],
    pub mass: f64,
    pub propellant: Option<f64>,
    /// The navigation base's axes in stable-member axes, by rows ([`from_gimbals`]).
    pub attitude: Matrix,
    /// Body rates, rad/s.
    pub rate: [f64; 3],
    /// The DECA's LGC thrust command, V.
    pub volts: f64,
    /// The DECA's engine latch.
    pub engine_on: bool,
    /// Whether the engine arm switch was on at the last exchange.
    pub armed: bool,
    /// The jets the ATCA saw requested at the last exchange and the valves let fire, as
    /// [`JETS`] bits.
    pub jets: u16,
    /// The jets the isolation valves close ([`closed_jets`]), and how many exchanges have
    /// requested one.
    pub closed: u16,
    pub isolated_requests: u32,
    /// The jets' thrusting time so far, s, summed over the jets: RCS use.
    pub jet_time: f64,
    /// The trim gimbal's pitch and roll, rad, and the drive on each (-1, 0 or +1) from
    /// channel 12 at the last exchange.
    pub gimbal: [f64; 2],
    pub trim: [f64; 2],
    /// Each jet's firing, if it has one.
    firings: [Option<Firing>; 16],
    /// The LR antenna's tilt, degrees: [`LR_POSITION1`] at position 1, 0 at position 2.
    pub antenna_angle: f64,
    /// Whether the rope commands the antenna to position 2 (channel 12 bit 13), as of the last
    /// exchange.
    pub antenna_to_two: bool,
    /// What the FDAI error needles showed at the last exchange, pulses ([`NEEDLE_STEP`]).
    pub needles: [i32; 3],
    /// The LM's first contact with the surface, if it has made one.
    pub touchdown: Option<Touchdown>,
    /// The crew's stick, pitch and roll (-1, 0 or +1), and channel 31 as they last wrote it
    /// and as the script had it then ([`Self::crew`]).
    pub stick: [i8; 2],
    crew_wrote: Option<(u16, u16)>,
    /// The body's X where the crew last let the stick go, stable-member axes: the DAP holds it.
    crew_held: [f64; 3],
    /// PIPA counts not yet sent: each under a pulse.
    remainder: [f64; 3],
    /// When the last step's first and last pulse of each axis accrued, s since the run began:
    /// its pulses come evenly between them ([`Self::pulse_cycles`]).
    pulse_times: [(f64, f64); 3],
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
    /// The words written into CDUX, CDUY and CDUZ.
    pub cdus: [u16; 3],
    /// What THRUST drained during the frame, signed pulses.
    pub drained: i32,
    /// The jets requested at the frame's end that the valves let fire, as [`JETS`] bits.
    pub jets: u16,
    /// The exchanges so far whose request included a jet the valves closed.
    pub isolated_requests: u32,
    /// The state at the frame's end.
    pub position: [f64; 3],
    pub velocity: [f64; 3],
    /// The height above the surface, m, and the velocity along the local up, m/s: position and
    /// velocity X over a flat Moon, over the sphere with `gravity central`.
    pub altitude: f64,
    pub climb: f64,
    pub attitude: Matrix,
    pub rate: [f64; 3],
    pub mass: f64,
    /// The DECA's command after the frame's drain, V.
    pub volts: f64,
    /// The jets' thrusting time so far, s, summed over the jets.
    pub jet_time: f64,
    /// The trim gimbal's pitch and roll at the frame's end, rad.
    pub gimbal: [f64; 2],
    /// What the landing radar answered at the frame's end, and what it saw then.
    pub radar: Radar,
    pub lr: Lr,
    /// What the FDAI error needles showed at the frame's end, pulses.
    pub needles: [i32; 3],
    /// The LM's first contact with the surface, by the frame's end.
    pub touchdown: Option<Touchdown>,
}

/// The LM's first contact with the surface: when, and how fast it was going.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Touchdown {
    /// When it reached the surface, s since the run began.
    pub seconds: f64,
    /// Its velocity along the local up and its speed across it, m/s, at the end of the frame it reached it in (up to a frame, some 17 ms, late).
    pub climb: f64,
    pub horizontal: f64,
}

/// What the landing radar sees, before it turns it into counts.
#[derive(Debug, Clone, Copy, PartialEq, Default)]
pub struct Lr {
    /// Along the range beam, ft.
    pub range: f64,
    /// Along the velocity beams X, Y and Z, ft/s.
    pub velocity: [f64; 3],
    pub range_good: bool,
    pub velocity_good: bool,
}

/// yaAGC's answer to `world`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Answer {
    /// What THRUST drained since the last exchange, signed pulses.
    pub thrust: i32,
    pub channel5: u16,
    pub channel6: u16,
    pub channel11: u16,
    pub channel12: u16,
    pub channel30: u16,
    /// What the FDAI error needles show, signed CDU command pulses for X, Y and Z (0174-0176).
    pub needles: [i32; 3],
}

impl Answer {
    /// The jets channels 5 and 6 request, as [`JETS`] bits.
    #[must_use]
    pub fn jets(&self) -> u16 {
        (self.channel5 & 0o377) | (self.channel6 & 0o377) << 8
    }
}

fn seconds(cycle: u64) -> f64 {
    #[allow(clippy::cast_precision_loss)]
    let cycle = cycle as f64;
    cycle / CYCLES_PER_SECOND
}

impl World {
    #[must_use]
    pub fn new(lm: &Lm) -> Self {
        Self {
            position: lm.position.unwrap_or([lm.altitude, 0.0, 0.0]),
            velocity: lm.velocity,
            mass: lm.mass,
            propellant: lm.propellant,
            attitude: from_gimbals(lm.attitude),
            rate: lm.rate,
            volts: 0.0,
            engine_on: false,
            armed: lm.armed,
            jets: 0,
            closed: 0,
            isolated_requests: 0,
            firings: [None; 16],
            gimbal: lm.gimbal,
            trim: [0.0; 2],
            jet_time: 0.0,
            antenna_angle: match lm.antenna {
                Antenna::One => LR_POSITION1,
                Antenna::Two => 0.0,
            },
            antenna_to_two: false,
            needles: [0; 3],
            touchdown: None,
            stick: [0; 2],
            crew_wrote: None,
            crew_held: [1.0, 0.0, 0.0],
            remainder: [0.0; 3],
            pulse_times: [(0.0, 0.0); 3],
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

    /// Gravity at `position`, m/s², stable-member axes.
    #[must_use]
    pub fn gravity(&self, position: [f64; 3]) -> [f64; 3] {
        if !self.lm.central {
            return [-LUNAR_G, 0.0, 0.0];
        }
        let from_centre = [position[0] + MOON_RADIUS, position[1], position[2]];
        let distance = from_centre.iter().map(|x| x * x).sum::<f64>().sqrt();
        from_centre.map(|x| -MU * x / distance.powi(3))
    }

    /// The CoG's offset from the thrust axis now, m: `cog` moved by `cog_shift` for each
    /// kilogram the DPS has burnt.
    fn cog(&self) -> [f64; 2] {
        let burnt = self.lm.mass - self.mass;
        std::array::from_fn(|i| self.lm.cog[i] + self.lm.cog_shift[i] * burnt)
    }

    /// The height above the surface, m, and the local up there: the plane X = 0 over a flat
    /// Moon, the sphere of [`MOON_RADIUS`] with `gravity central`.
    fn height(&self) -> (f64, [f64; 3]) {
        if !self.lm.central {
            return (self.position[0], [1.0, 0.0, 0.0]);
        }
        let from_centre = [self.position[0] + MOON_RADIUS, self.position[1], self.position[2]];
        let distance = from_centre.iter().map(|x| x * x).sum::<f64>().sqrt();
        (distance - MOON_RADIUS, from_centre.map(|x| x / distance))
    }

    /// Puts the LM on the surface below it, at rest.
    fn land(&mut self) {
        let (height, up) = self.height();
        for (position, up) in self.position.iter_mut().zip(up) {
            *position -= height * up;
        }
        self.velocity = [0.0; 3];
        self.rate = [0.0; 3];
    }

    /// The CDUs' words for the attitude now.
    #[must_use]
    pub fn cdus(&self) -> [u16; 3] {
        gimbals(&self.attitude).map(cdu_word)
    }

    /// Moves and turns the LM to `cycle` under the thrust and jets it has, and returns the
    /// PIPAs' whole pulses for the time, with the DPS's thrust.
    pub fn step(&mut self, cycle: u64) -> ([i32; 3], f64) {
        let (from, to) = (seconds(self.cycle), seconds(cycle.max(self.cycle)));
        let dt = to - from;
        self.cycle = cycle.max(self.cycle);
        let thrust = self.thrust();

        // The velocity the DPS gives (the rocket equation: the mass falls as it burns) along
        // body X, and the jets' push and torque over the time each is on in it.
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
        let mut impulse = [0.0; 3];
        let mut angular = [0.0; 3];
        for (jet, firing) in JETS.iter().zip(&mut self.firings) {
            let Some(on) = firing else { continue };
            let time = on.overlap(from, to);
            self.jet_time += time;
            let torque = self.lm.jet_torque(jet);
            for axis in 0..3 {
                impulse[axis] += jet.push[axis] * self.lm.jet_thrust * time;
                angular[axis] += torque[axis] * time;
            }
            if on.stop.is_some_and(|stop| stop + JET_OFF_DELAY <= to) {
                *firing = None;
            }
        }
        // The trim gimbal turns the thrust, which pushes at the pivot: below the CoG, and off
        // the CoG by -cog. A positive pitch angle tilts it toward +Z (NASSP's `SetThrusterDir`),
        // turning the LM about +Y; a positive roll toward -Y, about +Z.
        for (angle, drive) in self.gimbal.iter_mut().zip(self.trim) {
            *angle = (*angle + drive * GIMBAL_RATE * dt).clamp(-GIMBAL_LIMIT, GIMBAL_LIMIT);
        }
        let [pitch, roll] = self.gimbal;
        let axis = {
            let raw = [1.0, -roll, pitch];
            let norm = raw.iter().map(|c| c * c).sum::<f64>().sqrt();
            raw.map(|c| c / norm)
        };
        let [cog_y, cog_z] = self.cog();
        let pivot = [self.lm.rcs_height - GIMBAL_BELOW_RCS, -cog_y, -cog_z];
        let dps_torque = cross(pivot, axis.map(|c| c * thrust));
        for (angular, torque) in angular.iter_mut().zip(dps_torque) {
            *angular += torque * dt;
        }
        let mass = self.mass;
        self.mass -= burn;
        let dv_body: [f64; 3] = std::array::from_fn(|i| axis[i] * dv_thrust + impulse[i] / mass);

        // Euler's equations, a step over the frame, and the turn at the mean rate.
        let inertia = self.lm.pmi.map(|k| k * mass);
        let before = self.attitude;
        let (height, up) = self.height();
        let on_ground = height <= 0.0;
        if dt > 0.0 && !on_ground {
            let momentum: [f64; 3] = std::array::from_fn(|i| inertia[i] * self.rate[i]);
            let gyro = cross(self.rate, momentum);
            let rate: [f64; 3] = std::array::from_fn(|i| self.rate[i] + (angular[i] - gyro[i] * dt) / inertia[i]);
            let mean: [f64; 3] = std::array::from_fn(|i| (self.rate[i] + rate[i]) / 2.0 * dt);
            self.attitude = turn(&self.attitude, mean);
            self.rate = rate;
        }
        // What the PIPAs sense, in stable-member axes at the frame's mean attitude.
        let mean: Matrix = std::array::from_fn(|i| std::array::from_fn(|j| (before[i][j] + self.attitude[i][j]) / 2.0));
        let mut sensed = apply_transposed(&mean, dv_body);

        // Gravity at the middle of the step.
        let middle: [f64; 3] = std::array::from_fn(|i| self.position[i] + self.velocity[i] * dt / 2.0);
        let gravity = self.gravity(middle);
        let dv: [f64; 3] = std::array::from_fn(|i| sensed[i] + gravity[i] * dt);
        let rising: f64 = (0..3).map(|i| (self.velocity[i] + dv[i]) * up[i]).sum();
        if on_ground && rising <= 0.0 {
            // The ground holds it still, so thrust and ground together cancel gravity.
            sensed = gravity.map(|g| -g * dt);
            self.land();
        } else {
            let arriving = self.velocity;
            for ((position, velocity), dv) in self.position.iter_mut().zip(&mut self.velocity).zip(dv) {
                *position += (*velocity + dv / 2.0) * dt;
                *velocity += dv;
            }
            let (height, up) = self.height();
            if height < 0.0 {
                // Touchdown within the frame: it stops there.
                if self.touchdown.is_none() {
                    let climb: f64 = (0..3).map(|i| self.velocity[i] * up[i]).sum();
                    let speed2: f64 = self.velocity.iter().map(|v| v * v).sum();
                    // Back along the climb to where it crossed the surface.
                    let before = if climb < 0.0 { (height / climb).min(dt) } else { 0.0 };
                    self.touchdown = Some(Touchdown {
                        seconds: to - before,
                        climb,
                        horizontal: (speed2 - climb * climb).max(0.0).sqrt(),
                    });
                }
                self.land();
                // The ground stops it within the frame, and the PIPAs count the stop: all they
                // sense is what takes it from its velocity at the frame's start to rest.
                sensed = std::array::from_fn(|i| -arriving[i] - gravity[i] * dt);
            }
        }

        // The LR antenna drives to position 2 while the rope commands it.
        if self.antenna_to_two {
            self.antenna_angle = (self.antenna_angle - LR_DRIVE_RATE * dt).max(0.0);
        }

        // Each axis counts at a steady rate over the step, so its pulses come evenly: the k-th
        // when the count, from the remainder, reaches k (or −k).
        let mut pulses = [0; 3];
        for axis in 0..3 {
            let counted = self.lm.pipa_bias[axis] * dt + sensed[axis] * (1.0 - self.lm.pipa_scale[axis] * 1e-6);
            let rate = counted / PIPA_PULSE;
            let start = self.remainder[axis];
            let counts = start + rate;
            #[allow(clippy::cast_possible_truncation)]
            let whole = counts.trunc() as i32;
            pulses[axis] = whole;
            self.remainder[axis] = counts - f64::from(whole);
            let at = |k: i32| {
                let reached = f64::from(k) - start;
                from + (reached / rate).clamp(0.0, 1.0) * dt
            };
            self.pulse_times[axis] = if whole == 0 {
                (to, to)
            } else {
                (at(whole.signum()), at(whole))
            };
        }
        (pulses, thrust)
    }

    /// The cycles the last [`Self::step`]'s first and last pulse of each axis accrued at,
    /// rounded: the rest come evenly between them.
    #[must_use]
    pub fn pulse_cycles(&self) -> [(u64, u64); 3] {
        #[allow(clippy::cast_possible_truncation, clippy::cast_sign_loss)]
        let cycle = |time: f64| (time * CYCLES_PER_SECOND).round() as u64;
        self.pulse_times.map(|(first, last)| (cycle(first), cycle(last)))
    }

    /// The DECA and the ATCA take yaAGC's answer: what THRUST drained, the engine's channels
    /// and the jets' as they are now.
    pub fn exchange(&mut self, answer: &Answer) {
        self.deca(answer.thrust, answer.channel11, answer.channel30);
        self.atca(answer.jets());
        self.trim = [0, 2].map(|n| {
            let bit = |k: usize| f64::from(u8::from(answer.channel12 & TRIM_BITS[k] != 0));
            bit(n) - bit(n + 1)
        });
        self.needles = answer.needles;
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

    /// The isolation valves, from channel 32 ([`closed_jets`]).
    pub fn valves(&mut self, channel32: u16) {
        self.closed = closed_jets(channel32);
    }

    /// The ATCA samples the jet requests, as [`JETS`] bits: a jet that comes on starts a
    /// firing now, and one that goes off ends it, at least [`JET_MINIMUM`] after its start. A
    /// jet the valves close never fires.
    pub fn atca(&mut self, requested: u16) {
        if requested & self.closed != 0 {
            self.isolated_requests += 1;
        }
        let jets = requested & !self.closed;
        let now = seconds(self.cycle);
        for (n, firing) in self.firings.iter_mut().enumerate() {
            let (was, is) = (self.jets & 1 << n != 0, jets & 1 << n != 0);
            if is && !was {
                *firing = Some(Firing { start: now, stop: None });
            } else if was
                && !is
                && let Some(on) = firing
            {
                on.stop = Some(now.max(on.start + JET_MINIMUM));
            }
        }
        self.jets = jets;
    }

    /// The crew on the RHC in P66, with `crew-nulls`, at a frame's end: channel 31 to write now,
    /// if it is to change, from `scripted`, channel 31 as the script's `input:` lines have it.
    ///
    /// The crew lean the LM against its horizontal velocity, as they read it on the crossed
    /// pointers: they want the body's X axis [`CREW_GAIN`] a m/s from the local vertical, the
    /// other way (at most [`CREW_TILT_LIMIT`]). While the attitude the DAP holds, where they last
    /// let the stick go (at first stable-member X, where P66 holds it), is more than
    /// [`CREW_PUSH`] off that about body Y or Z, they push the stick in pitch or roll, and let it
    /// go once the attitude is within [`CREW_LET_GO`] or past. The DAP turns the LM at its rate
    /// command while the stick is out and holds where it was let go. They judge by the held
    /// attitude, not the FDAI's moment to moment: the DAP's hold wanders a degree about it
    /// (deadband and overshoot), and pushing on that makes a push every second or two and
    /// doubles the RCS the flight takes. It is a proportional pilot: with the thrust tilted off
    /// the body's X by `t` (a CoG off the axis), the drift settles near `t` / [`CREW_GAIN`] a m/s.
    /// They leave the stick to the script while it has the RHC out of detent, and below
    /// [`CREW_FLOOR`], so the LM isn't turning as it lands.
    pub fn crew(&mut self, scripted: u16) -> Option<u16> {
        let from = self.lm.crew_nulls?;
        let active = seconds(self.cycle) >= from && self.height().0 > CREW_FLOOR && scripted & RHC_OUT != 0;
        let before = self.stick;
        self.stick = if active { self.steer() } else { [0; 2] };
        if before != [0; 2] && self.stick == [0; 2] {
            self.crew_held = self.attitude[0];
        }
        let mut value = scripted;
        if self.stick != [0; 2] {
            value &= !RHC_OUT;
            for (way, bits) in self.stick.iter().zip([RHC_PITCH, RHC_ROLL]) {
                match way {
                    1 => value &= !bits[0],
                    -1 => value &= !bits[1],
                    _ => {}
                }
            }
        }
        let last = self.crew_wrote.replace((value, scripted));
        if last == Some((value, scripted)) {
            return None;
        }
        // The channel is already `scripted` unless the crew's last write changed it since the
        // script last did.
        let channel_scripted = last.is_none_or(|(wrote, then)| wrote == then || then != scripted);
        (value != scripted || !channel_scripted).then_some(value)
    }

    /// The crew's stick for the attitude and velocity now ([`Self::crew`]).
    fn steer(&self) -> [i8; 2] {
        let (_, up) = self.height();
        let climb: f64 = (0..3).map(|i| self.velocity[i] * up[i]).sum();
        let across: [f64; 3] = std::array::from_fn(|i| self.velocity[i] - climb * up[i]);
        let speed = across.iter().map(|v| v * v).sum::<f64>().sqrt();
        let tilt = (CREW_GAIN * speed).min(CREW_TILT_LIMIT);
        // The X axis they want: up, leaned by `tilt` against `across`.
        let want: [f64; 3] = if speed > 0.0 {
            std::array::from_fn(|i| up[i] * tilt.cos() - across[i] / speed * tilt.sin())
        } else {
            up
        };
        // The turn that takes the body's X there, in body axes: about Y is pitch, about Z roll.
        let pointing = if self.stick == [0; 2] {
            self.crew_held
        } else {
            self.attitude[0]
        };
        let off = cross(pointing, want);
        let body: [f64; 3] = std::array::from_fn(|i| self.attitude[i].iter().zip(off).map(|(a, b)| a * b).sum());
        let mut stick = self.stick;
        for (way, error) in stick.iter_mut().zip([body[1], body[2]]) {
            if *way == 0 {
                if error.abs() > CREW_PUSH {
                    *way = if error > 0.0 { 1 } else { -1 };
                }
            } else if error * f64::from(*way) < CREW_LET_GO {
                *way = 0;
            }
        }
        stick
    }

    /// The rope's LR antenna command, from channel 12 as the last exchange read it.
    pub fn antenna_command(&mut self, channel12: u16) {
        self.antenna_to_two = channel12 & LR_POSITION_COMMAND != 0;
    }

    /// The antenna's beam axes X, Y and Z in the LM's body axes, as NASSP builds them for the
    /// antenna's tilt: each a column of the antenna-to-body matrix.
    fn beams(&self) -> [[f64; 3]; 3] {
        let (sa, ca) = LR_ALPHA.to_radians().sin_cos();
        let (sb, cb) = (-self.antenna_angle).to_radians().sin_cos();
        [[cb, sa * sb, -sb * ca], [0.0, ca, sa], [sb, -sa * cb, cb * ca]]
    }

    /// What the landing radar sees now: NASSP's `LEM_LR::Timestep` over the surface below, the beams
    /// turned with the body.
    #[must_use]
    pub fn lr(&self) -> Lr {
        let [x, y, z] = self.beams().map(|axis| apply_transposed(&self.attitude, axis));
        let (sr, cr) = LR_RANGE_BEAM.to_radians().sin_cos();
        // The range beam, −cos X − sin Z in antenna axes, in the stable member's; its cosine
        // from the downward vertical (−up). The radar is LR_BELOW down the body's −X.
        let beam = [0, 1, 2].map(|i| -cr * x[i] - sr * z[i]);
        let (altitude, up) = self.height();
        let cos = -dot(beam, up);
        let height = altitude - LR_BELOW * dot(self.attitude[0], up);
        let mut range = height / cos / FEET;
        if range < 0.0 {
            range = 1_000_000.0;
        }
        let along = |axis: [f64; 3]| axis.iter().zip(&self.velocity).map(|(a, v)| a * v).sum::<f64>() / FEET;
        let good = range > 10.0 && range < 50_000.0;
        Lr {
            range,
            velocity: [along(x), along(y), along(z)],
            range_good: good,
            velocity_good: good,
        }
    }

    /// What the landing radar answers now, as NASSP's LR: the counts (truncated, as its
    /// `(int16_t)` casts do) and the discretes, inverted.
    #[must_use]
    pub fn radar(&self) -> Radar {
        let lr = self.lr();
        #[allow(clippy::cast_possible_truncation, clippy::cast_sign_loss)]
        let count = |value: f64| Some(value.clamp(0.0, 32767.0) as u16);
        let scale = if lr.range >= LR_LOW_SCALE_BELOW {
            LR_HIGH_SCALE_FT
        } else {
            LR_LOW_SCALE_FT
        };
        let mut discretes = LR_DISCRETES;
        if lr.range_good {
            discretes &= !LR_DATA_GOOD;
            if lr.range < LR_LOW_SCALE_BELOW {
                discretes &= !LR_LOW_SCALE;
            }
        }
        if lr.velocity_good {
            discretes &= !LR_VELOCITY_GOOD;
        }
        if self.antenna_angle >= LR_POSITION1 {
            discretes &= !LR_POSITION_1;
        }
        if self.antenna_angle <= 0.0 {
            discretes &= !LR_POSITION_2;
        }
        Radar {
            velocity: [0, 1, 2].map(|i| count(LR_VELOCITY_ZERO + lr.velocity[i] / LR_VELOCITY_FPS[i])),
            range: count(lr.range / scale),
            discretes: Some(discretes),
        }
    }

    /// A frame's record, after [`Self::step`] and [`Self::exchange`].
    #[must_use]
    pub fn frame(&self, pulses: [i32; 3], cdus: [u16; 3], thrust: f64, drained: i32) -> Frame {
        let (altitude, up) = self.height();
        Frame {
            cycle: self.cycle,
            thrust,
            pulses,
            cdus,
            drained,
            jets: self.jets,
            isolated_requests: self.isolated_requests,
            position: self.position,
            velocity: self.velocity,
            altitude,
            climb: (0..3).map(|i| self.velocity[i] * up[i]).sum(),
            attitude: self.attitude,
            rate: self.rate,
            mass: self.mass,
            volts: self.volts,
            jet_time: self.jet_time,
            gimbal: self.gimbal,
            radar: self.radar(),
            lr: self.lr(),
            needles: self.needles,
            touchdown: self.touchdown,
        }
    }
}

/// Reads yaAGC's answer to `world`: `World THRUST T ALTM A CH5 C CH6 C CH11 C CH12 C CH30 C
/// NEEDLES X,Y,Z`, counts in decimal and channels in octal.
pub(crate) fn parse_answer(answer: &str) -> Option<Answer> {
    let line = answer.lines().find(|line| line.starts_with("World THRUST "))?;
    let octal = |word: &str| u16::from_str_radix(word, 8).ok();
    match line.split_whitespace().collect::<Vec<_>>()[..] {
        [
            "World",
            "THRUST",
            thrust,
            "ALTM",
            _,
            "CH5",
            ch5,
            "CH6",
            ch6,
            "CH11",
            ch11,
            "CH12",
            ch12,
            "CH30",
            ch30,
            "NEEDLES",
            needles,
        ] => Some(Answer {
            thrust: thrust.parse().ok()?,
            channel5: octal(ch5)?,
            channel6: octal(ch6)?,
            channel11: octal(ch11)?,
            channel12: octal(ch12)?,
            channel30: octal(ch30)?,
            needles: {
                let needles: Vec<i32> = needles.split(',').map(str::parse).collect::<Result<_, _>>().ok()?;
                needles.try_into().ok()?
            },
        }),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn frame_seconds() -> f64 {
        seconds(FRAME)
    }

    fn close(a: [f64; 3], b: [f64; 3], within: f64) -> bool {
        a.iter().zip(&b).all(|(a, b)| (a - b).abs() < within)
    }

    #[test]
    fn parses_the_header() {
        let lm = Lm::parse("altitude 152.4m, velocity -1 0 2.5 m/s, mass 7327kg, propellant 300kg, disarmed").unwrap();
        assert_eq!(lm.altitude, 152.4);
        assert_eq!(lm.velocity, [-1.0, 0.0, 2.5]);
        assert_eq!(lm.mass, 7327.0);
        assert_eq!(lm.propellant, Some(300.0));
        assert!(!lm.armed);
        let lm = Lm::parse(
            "attitude 90 0 -45 deg, rate 0 1 0 deg/s, pmi 1 2 3 m2, jet 400N, quads 1.5m, rcs-height 0.9m, cog 0.02 -0.01 m",
        )
        .unwrap();
        assert!(close(lm.attitude, [90f64.to_radians(), 0.0, (-45f64).to_radians()], 1e-12));
        assert!(close(lm.rate, [0.0, 1f64.to_radians(), 0.0], 1e-12));
        assert_eq!(lm.pmi, [1.0, 2.0, 3.0]);
        assert_eq!((lm.jet_thrust, lm.quad_arm, lm.rcs_height), (400.0, 1.5, 0.9));
        assert_eq!(lm.cog, [0.02, -0.01]);
        assert!(Lm::parse("cog 0.02 m").is_err());
        let lm = Lm::parse("gimbal 1 -0.5 deg").unwrap();
        assert!(close(
            [lm.gimbal[0], lm.gimbal[1], 0.0],
            [1f64.to_radians(), (-0.5f64).to_radians(), 0.0],
            1e-12
        ));
        assert_eq!(Lm::parse("").unwrap(), Lm::default());
        assert!(Lm::parse("altitude 150ft").is_err());
        let lm = Lm::parse("gravity central, pipa-bias 0.4 -0.3 0.5 cm/s2, pipa-scale 300 -200 500 ppm").unwrap();
        assert!(lm.central);
        assert!(close(lm.pipa_bias, [0.004, -0.003, 0.005], 1e-12));
        assert_eq!(lm.pipa_scale, [300.0, -200.0, 500.0]);
        assert!(Lm::parse("gravity flat").is_err());
        assert!(Lm::parse("velocity 1 2 m/s").is_err());
        assert!(Lm::parse("attitude 1 2 x deg").is_err());
        assert!(Lm::parse("spin 3").is_err());
    }

    #[test]
    fn reads_the_answer() {
        assert_eq!(
            parse_answer("World THRUST -12 ALTM 0 CH5 00101 CH6 00002 CH11 10000 CH12 01400 CH30 37773 NEEDLES 5,-46,0\n"),
            Some(Answer {
                thrust: -12,
                channel5: 0o101,
                channel6: 0o2,
                channel11: 0o10000,
                channel12: 0o1400,
                channel30: 0o37773,
                needles: [5, -46, 0],
            })
        );
        assert_eq!(
            parse_answer("World THRUST -12 ALTM 0 CH5 00101 CH6 00002 CH11 10000 CH12 01400 CH30 37773\n"),
            None,
            "a stale yaAGC, without patch 0033"
        );
        assert_eq!(parse_answer("Usage: world DX,DY,DZ CX,CY,CZ\n"), None);
    }

    #[test]
    fn the_jet_table_is_in_channel_order_and_balanced() {
        assert_eq!(jet_bit("B4U"), Some(1), "channel 5 bit 1");
        assert_eq!(jet_bit("B1D"), Some(0o200), "channel 5 bit 8");
        assert_eq!(jet_bit("B3A"), Some(0o400), "channel 6 bit 1");
        assert_eq!(jet_bit("B1L"), Some(0o100000), "channel 6 bit 8");
        let lm = Lm::default();
        // Each quad's corner holds its name's number, and its jets their names' directions.
        for jet in &JETS {
            let quad = match jet.quad {
                [-1.0, 1.0] => '1',
                [-1.0, -1.0] => '2',
                [1.0, -1.0] => '3',
                _ => '4',
            };
            assert_eq!(jet.name.chars().nth(1), Some(quad), "{jet:?}");
            let exhaust = jet.push.map(|p| -p);
            let way = match exhaust {
                [1.0, _, _] => 'U',
                [-1.0, _, _] => 'D',
                [_, _, 1.0] => 'F',
                [_, _, -1.0] => 'A',
                [_, -1.0, _] => 'L',
                _ => 'R',
            };
            assert_eq!(jet.name.chars().nth(2), Some(way), "{jet:?}");
        }
        // All 16 together push and turn nothing.
        let torque = JETS.iter().fold([0.0; 3], |sum, jet| {
            let t = lm.jet_torque(jet);
            std::array::from_fn(|i| sum[i] + t[i])
        });
        assert!(close(torque, [0.0; 3], 1e-9), "{torque:?}");
        // The four down-firing jets push up and turn nothing (+X translation, the ullage jets).
        let down = ["A4D", "B3D", "A2D", "B1D"].map(|name| JETS.iter().find(|j| j.name == name).unwrap());
        let torque = down.iter().fold([0.0; 3], |sum, jet| {
            let t = lm.jet_torque(jet);
            std::array::from_fn(|i| sum[i] + t[i])
        });
        assert!(close(torque, [0.0; 3], 1e-9), "{torque:?}");
        // B1D and A2D push up (+X) on the left (−Y, quads 1 and 2): r × F is (0, ±a f, a f) for
        // r = (h, −a, ±a), so together they turn the LM about +Z only.
        let left = ["B1D", "A2D"].map(|name| JETS.iter().find(|j| j.name == name).unwrap());
        let torque = left.iter().fold([0.0; 3], |sum, jet| {
            let t = lm.jet_torque(jet);
            std::array::from_fn(|i| sum[i] + t[i])
        });
        let arm = lm.quad_arm * lm.jet_thrust;
        assert!(close(torque, [0.0, 0.0, 2.0 * arm], 1e-9), "{torque:?}");
    }

    #[test]
    fn gimbal_angles_round_trip_and_turn_as_the_body_does() {
        for angles in [[0.1, -0.7, 0.3], [2.5, 1.2, -1.0], [-3.0, 0.0, 1.4]] {
            let back = gimbals(&from_gimbals(angles));
            assert!(close(back, angles, 1e-12), "{angles:?} came back as {back:?}");
        }
        // With the inner and middle gimbals at 0, a turn about body X is the outer angle's.
        let body = turn(&from_gimbals([0.0; 3]), [0.25, 0.0, 0.0]);
        assert!(close(gimbals(&body), [0.25, 0.0, 0.0], 1e-12));
        // With the outer and middle at 0, a turn about body Y is the inner angle's.
        let body = turn(&from_gimbals([0.0; 3]), [0.0, -0.5, 0.0]);
        assert!(close(gimbals(&body), [0.0, -0.5, 0.0], 1e-12));
        // With the outer at 0, a turn about body Z is the middle angle's.
        let body = turn(&from_gimbals([0.0, 0.3, 0.0]), [0.0, 0.0, 0.2]);
        assert!(close(gimbals(&body), [0.0, 0.3, 0.2], 1e-12));
    }

    #[test]
    fn cdu_words_count_two_to_the_fifteen_a_revolution() {
        assert_eq!(cdu_word(0.0), 0);
        assert_eq!(cdu_word(std::f64::consts::FRAC_PI_2), 0o20000);
        assert_eq!(cdu_word(-std::f64::consts::FRAC_PI_2), 0o60000);
        assert_eq!(cdu_word(-1e-9), 0o77777, "just under 0 is the last count");
        assert_eq!(cdu_word(std::f64::consts::TAU / 32768.0 * 1.5), 1, "truncated");
    }

    #[test]
    fn the_atca_times_a_firing_as_nassp() {
        let (frame, one) = (frame_seconds(), jet_bit("B4U").unwrap());
        // On at a frame's end, off at the next: thrust from 19 ms after the one until 15 ms after
        // the other, 4 ms short of the frame.
        let mut world = World::new(&Lm::default());
        world.step(FRAME);
        world.atca(one);
        let start = seconds(FRAME);
        let on = world.firings[0].unwrap();
        world.step(2 * FRAME);
        world.atca(0);
        let off = world.firings[0].unwrap();
        assert_eq!(off.start, start);
        assert_eq!(off.stop, Some(start + frame));
        let thrusting: f64 = (2..6)
            .map(|n| off.overlap(seconds(n * FRAME), seconds((n + 1) * FRAME)))
            .sum();
        let shortened = frame - JET_ON_DELAY + JET_OFF_DELAY;
        assert!((thrusting + on.overlap(start, start + frame) - shortened).abs() < 1e-12);
        assert_eq!(on.overlap(start, start + JET_ON_DELAY), 0.0);
        // A request shorter than 13 ms still lasts 13 ms.
        let mut world = World::new(&Lm::default());
        world.atca(one);
        world.cycle = 100;
        world.atca(0);
        assert_eq!(world.firings[0].unwrap().stop, Some(JET_MINIMUM));
        // And the firing is gone once its thrust has stopped.
        for n in 1..4 {
            world.step(n * FRAME);
        }
        assert_eq!(world.firings[0], None);
    }

    #[test]
    fn a_couple_turns_the_lm_at_its_torque_over_its_inertia() {
        // A2D pushes +X at quad 2 (−Y, −Z) and B4U −X at quad 4 (+Y, +Z): a couple that pushes
        // nothing and turns the LM about −Y and +Z.
        let lm = Lm::default();
        let jets = jet_bit("B4U").unwrap() | jet_bit("A2D").unwrap();
        let torque: [f64; 3] = {
            let a = lm.jet_torque(&JETS[0]);
            let b = lm.jet_torque(&JETS[5]);
            std::array::from_fn(|i| a[i] + b[i])
        };
        let mut world = World::new(&lm);
        world.atca(jets);
        let frames = 60;
        let mut pulses = [0; 3];
        for n in 1..=frames {
            let (p, _) = world.step(n * FRAME);
            pulses = std::array::from_fn(|i| pulses[i] + p[i]);
        }
        let thrusting = seconds(frames * FRAME) - JET_ON_DELAY;
        let expected: [f64; 3] = std::array::from_fn(|i| torque[i] / (lm.pmi[i] * lm.mass) * thrusting);
        // The gyroscopic term is second order: well under 1% here.
        for axis in 0..3 {
            assert!(
                (world.rate[axis] - expected[axis]).abs() <= expected[1].abs() * 0.01,
                "{:?} against {expected:?}",
                world.rate
            );
        }
        assert!(expected[1].abs() > 0.0 && expected[2].abs() > 0.0 && expected[0] == 0.0);
        assert_eq!(pulses, [0; 3], "a couple pushes nothing");
        assert!(
            (world.jet_time - 2.0 * thrusting).abs() < 1e-9,
            "{} jet-seconds",
            world.jet_time
        );
        // The mass doesn't change with jets only, and the position only falls.
        assert_eq!(world.mass, lm.mass);
    }

    #[test]
    fn a_cog_off_the_thrust_axis_turns_the_lm() {
        // The CoG 2 cm toward +Y and 1 cm toward -Z: the thrust line passes -Y, +Z of it, so the
        // DPS turns the LM about +Z and +Y.
        let lm = Lm {
            cog: [0.02, -0.01],
            ..Lm::default()
        };
        let mut world = World::new(&lm);
        world.deca(1000, ENGINE_ON, 0);
        let mut impulse = 0.0;
        for n in 1..=60 {
            let before = world.cycle;
            let (_, thrust) = world.step(n * FRAME);
            impulse += thrust * seconds(n * FRAME - before);
        }
        assert!(impulse > 0.0);
        let inertia = lm.pmi.map(|k| k * lm.mass);
        let expected = [0.0, 0.01 * impulse / inertia[1], 0.02 * impulse / inertia[2]];
        for axis in 0..3 {
            assert!(
                (world.rate[axis] - expected[axis]).abs() <= expected[2] * 0.02,
                "{:?} against {expected:?}",
                world.rate
            );
        }
        assert_eq!(world.jet_time, 0.0);
    }

    fn trim_answer(channel12: u16) -> Answer {
        Answer {
            thrust: 0,
            channel5: 0,
            channel6: 0,
            channel11: 0,
            channel12,
            channel30: ARMED_CHANNEL30,
            needles: [0; 3],
        }
    }

    #[test]
    fn a_closed_valve_keeps_its_pair_from_firing_and_counts_the_request() {
        // Each valve closes one jet of channel 5 and one of channel 6, the 16 jets once each.
        let all: Vec<u16> = (0..8).map(|n| closed_jets(!(1 << n) & 0o77777)).collect();
        assert!(
            all.iter()
                .all(|pair| pair.count_ones() == 2 && pair & 0o377 != 0 && pair >> 8 != 0),
            "{all:?}"
        );
        assert_eq!(all.iter().fold(0, |a, b| a | b), 0o177777);
        assert_eq!(closed_jets(0o77777), 0);
        // Valve 1 (channel 32 bit 1 clear) closes A4D (channel 5 bit 2) and A4R (channel 6 bit 7).
        let mut world = World::new(&Lm::default());
        world.valves(0o77776);
        assert_eq!(world.closed, 0o2 | 0o100 << 8);
        world.atca(0o22);
        assert_eq!((world.jets, world.isolated_requests), (0o20, 1));
        world.atca(0o20);
        assert_eq!((world.jets, world.isolated_requests), (0o20, 1));
        world.valves(0o77777);
        world.atca(0o22);
        assert_eq!((world.jets, world.isolated_requests), (0o22, 1));
    }

    #[test]
    fn the_crew_push_the_stick_against_the_drift_and_leave_it_to_the_script() {
        let hold = 0o67777;
        let lm = Lm::parse("velocity 0 2 0 m/s, crew-nulls from 8s").unwrap();
        assert_eq!(lm.crew_nulls, Some(8.0));
        assert!(Lm::parse("crew-nulls 8s").is_err());
        let mut world = World::new(&lm);
        assert_eq!(world.crew(hold), None, "not before 8 s");
        world.cycle = (8.0 * CYCLES_PER_SECOND).ceil() as u64;
        // 2 m/s along +Y: they lean X towards -Y, a turn about -Z, so -roll (bits 15 and 6 clear).
        let pushed = hold & !RHC_OUT & !RHC_ROLL[1];
        assert_eq!((world.crew(hold), world.stick), (Some(pushed), [0, -1]));
        assert_eq!(world.crew(hold), None, "already written");
        // The script takes the stick out of detent: the crew let go, and the channel is its.
        let yaw = hold & !RHC_OUT & !0o4;
        assert_eq!((world.crew(yaw), world.stick), (None, [0, 0]));
        assert_eq!(world.crew(hold), Some(pushed));
        // Let go leaned far enough, the DAP holds that attitude, and they leave the stick.
        let lean = (CREW_GAIN * 2.0).min(CREW_TILT_LIMIT);
        world.attitude = [[lean.cos(), -lean.sin(), 0.0], [lean.sin(), lean.cos(), 0.0], [0.0, 0.0, 1.0]];
        world.crew(yaw);
        assert_eq!((world.crew(hold), world.stick), (None, [0, 0]));
        // Below the floor they leave the stick, however it drifts.
        let mut world = World::new(&lm);
        world.cycle = (8.0 * CYCLES_PER_SECOND).ceil() as u64;
        world.position[0] = CREW_FLOOR - 1.0;
        assert_eq!((world.crew(hold), world.stick), (None, [0, 0]));
        world.position[0] = CREW_FLOOR + 1.0;
        assert_eq!(world.crew(hold), Some(pushed));
    }

    #[test]
    fn channel_12_drives_the_gimbal_at_its_rate_to_its_stops() {
        let mut world = World::new(&Lm::default());
        // +pitch and -roll for 2 s: 0.4° each way.
        world.exchange(&trim_answer(TRIM_BITS[0] | TRIM_BITS[3]));
        assert_eq!(world.trim, [1.0, -1.0]);
        world.step(crate::oracle::cycles(2.0));
        let expected = 0.4f64.to_radians();
        assert!(
            (world.gimbal[0] - expected).abs() < 1e-6 && (world.gimbal[1] + expected).abs() < 1e-6,
            "{:?}",
            world.gimbal
        );
        // Both of an axis's bits, or neither, hold it.
        world.exchange(&trim_answer(TRIM_BITS[0] | TRIM_BITS[1]));
        assert_eq!(world.trim, [0.0, 0.0]);
        let held = world.gimbal;
        world.step(crate::oracle::cycles(6.0));
        assert_eq!(world.gimbal, held);
        // -pitch for 60 s runs it to the stop, 6°.
        world.exchange(&trim_answer(TRIM_BITS[1]));
        world.step(crate::oracle::cycles(70.0));
        assert!((world.gimbal[0] + GIMBAL_LIMIT).abs() < 1e-12, "{:?}", world.gimbal);
    }

    #[test]
    fn the_gimbal_turns_the_lm_and_trims_out_a_cog_offset() {
        let thrusting = |lm: &Lm| {
            let mut world = World::new(lm);
            world.deca(1000, ENGINE_ON, 0);
            for n in 1..=60 {
                world.step(n * FRAME);
            }
            world.rate
        };
        // +1° of pitch: the thrust tilts toward +Z below the CoG, turning the LM about +Y; +1° of
        // roll toward -Y, about +Z.
        let rate = thrusting(&Lm {
            gimbal: [1f64.to_radians(), 0.0],
            ..Lm::default()
        });
        assert!(rate[1] > 1e-3 && rate[0].abs() < 1e-9 && rate[2].abs() < 1e-9, "{rate:?}");
        let rate = thrusting(&Lm {
            gimbal: [0.0, 1f64.to_radians()],
            ..Lm::default()
        });
        assert!(rate[2] > 1e-3 && rate[0].abs() < 1e-9 && rate[1].abs() < 1e-9, "{rate:?}");
        // The CoG 2 cm toward +Y and 1 cm toward -Z, and the gimbal at cog_z/depth in pitch and
        // -cog_y/depth in roll: the thrust line passes through the CoG and turns nothing.
        let lm = Lm::default();
        let depth = GIMBAL_BELOW_RCS - lm.rcs_height;
        let (cog_y, cog_z) = (0.02, -0.01);
        let rate = thrusting(&Lm {
            cog: [cog_y, cog_z],
            gimbal: [cog_z / depth, -cog_y / depth],
            ..lm
        });
        assert!(rate.iter().all(|w| w.abs() < 1e-12), "{rate:?}");
    }

    #[test]
    fn a_tilted_lm_thrusts_into_the_tilt() {
        // Pitched 30° (inner gimbal): body X is (cos 30°, 0, sin 30°) in stable-member axes.
        let lm = Lm {
            attitude: [0.0, -30f64.to_radians(), 0.0],
            ..Lm::default()
        };
        let mut world = World::new(&lm);
        assert_eq!(world.cdus(), [0, cdu_word(-30f64.to_radians()), 0]);
        world.deca(1000, ENGINE_ON, 0);
        let mut sum = [0; 3];
        for n in 1..=120 {
            let (p, _) = world.step(n * FRAME);
            sum = std::array::from_fn(|i| sum[i] + p[i]);
        }
        let dv = 311.0 * G0 * (lm.mass / world.mass).ln() / PIPA_PULSE;
        let axis = world.attitude[0];
        assert!(
            close(axis, [30f64.to_radians().cos(), 0.0, 30f64.to_radians().sin()], 1e-12),
            "{axis:?}"
        );
        for i in 0..3 {
            assert!(
                (f64::from(sum[i]) - dv * axis[i]).abs() <= 1.0,
                "{sum:?} against {dv} along {axis:?}"
            );
        }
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
    fn the_cog_moves_as_the_dps_burns() {
        let lm = Lm::parse("cog 0.02 -0.01 m, cog-shift 0.1 -0.05 mm/kg").unwrap();
        assert_eq!(lm.cog_shift, [0.0001, -0.00005]);
        let mut world = World::new(&lm);
        assert_eq!(world.cog(), [0.02, -0.01]);
        world.deca(1000, ENGINE_ON, 0);
        for frame in 1..=300 {
            world.step(frame * FRAME);
        }
        let burnt = lm.mass - world.mass;
        assert!(burnt > 10.0, "{burnt} kg");
        let [y, z] = world.cog();
        assert!((y - (0.02 + 0.0001 * burnt)).abs() < 1e-12);
        assert!((z - (-0.01 - 0.00005 * burnt)).abs() < 1e-12);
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

    #[test]
    fn the_pulses_come_at_the_cycles_they_accrue() {
        // On the ground X counts lunar g steadily, a pulse every PIPA_PULSE / LUNAR_G s: each
        // frame's first and last fall within it, and the gaps between them, within a frame and
        // across frames, are that period (to the cycle the rounding costs).
        let lm = Lm {
            altitude: 0.0,
            ..Lm::default()
        };
        let mut world = World::new(&lm);
        let period = PIPA_PULSE / LUNAR_G * CYCLES_PER_SECOND;
        let mut last: Option<u64> = None;
        for frame in 1..=60 {
            let pulses = world.step(frame * FRAME).0[0];
            let (first, end) = world.pulse_cycles()[0];
            assert!(pulses > 0);
            assert!(
                ((frame - 1) * FRAME..=frame * FRAME).contains(&first),
                "{first} in frame {frame}"
            );
            assert!((first..=frame * FRAME).contains(&end), "{end} in frame {frame}");
            #[allow(clippy::cast_precision_loss)]
            let spread = (end - first) as f64;
            assert!(
                (spread - period * f64::from(pulses - 1)).abs() <= 1.0,
                "frame {frame}: {spread}"
            );
            if let Some(last) = last {
                #[allow(clippy::cast_precision_loss)]
                let gap = (first - last) as f64;
                assert!((gap - period).abs() <= 1.0, "frame {frame}: {gap} after the last");
            }
            last = Some(end);
        }
    }

    #[test]
    fn central_gravity_pulls_towards_the_centre() {
        let lm = Lm {
            altitude: 3000.0,
            velocity: [0.0, 20.0, 0.0],
            central: true,
            ..Lm::default()
        };
        let mut world = World::new(&lm);
        let frames = 600;
        for frame in 1..=frames {
            assert_eq!(world.step(frame * FRAME).0, [0; 3], "free fall counts nothing");
        }
        #[allow(clippy::cast_precision_loss)]
        let t = frames as f64 * frame_seconds();
        let distance = MOON_RADIUS + 3000.0;
        let g = MU / (distance * distance);
        assert!((world.velocity[0] + g * t).abs() < 1e-3, "{:?}", world.velocity);
        // Moving along Y, the pull turns towards −Y by the angle travelled.
        let turned = -g * (20.0 * t * t / 2.0) / distance;
        assert!((world.velocity[1] - 20.0 - turned).abs() < 1e-5, "{:?}", world.velocity);
        assert!(world.velocity[1] < 20.0);
    }

    #[test]
    fn touchdown_records_the_first_contact() {
        // From 150 m at 2 m/s along Y it falls for sqrt(300 / g) s and hits at g times that.
        let lm = Lm {
            velocity: [0.0, 2.0, 0.0],
            ..Lm::default()
        };
        let mut world = World::new(&lm);
        let (mut frame, mut pulses) = (0, [0; 3]);
        while world.touchdown.is_none() {
            frame += 1;
            pulses = world.step(frame * FRAME).0;
        }
        let fall = (300.0 / LUNAR_G).sqrt();
        let touchdown = world.touchdown.unwrap();
        assert!((touchdown.seconds - fall).abs() < 1e-3, "{touchdown:?}");
        assert!(
            (touchdown.climb + LUNAR_G * fall).abs() < LUNAR_G * frame_seconds() * 1.01,
            "{touchdown:?}"
        );
        assert!((touchdown.horizontal - 2.0).abs() < 1e-9, "{touchdown:?}");
        // The PIPAs count the stop, up X and back along Y, as navigation must to stay with it.
        let stop = [-touchdown.climb, -2.0, 0.0];
        assert!(
            close(pulses.map(|p| f64::from(p) * PIPA_PULSE), stop, 2.0 * PIPA_PULSE),
            "{pulses:?}"
        );
        world.step((frame + 100) * FRAME);
        assert_eq!(world.touchdown, Some(touchdown), "only the first contact counts");
        assert_eq!(world.frame([0; 3], [0; 3], 0.0, 0).touchdown, Some(touchdown));
    }

    #[test]
    fn central_gravity_lands_on_the_sphere() {
        // At 1000 m/s along Z from 100 m up it falls for some 14 s and 14 km, where the sphere
        // is some 55 m below the plane X = 0.
        let lm = Lm {
            altitude: 100.0,
            velocity: [0.0, 0.0, 1000.0],
            central: true,
            ..Lm::default()
        };
        let mut world = World::new(&lm);
        for frame in 1..=60 * 20 {
            world.step(frame * FRAME);
        }
        assert!(world.height().0.abs() < 1e-6, "{:?}", world.position);
        assert!(world.position[0] < -40.0, "{:?}", world.position);
        assert_eq!(world.velocity, [0.0; 3]);
        let position = world.position;
        world.step(60 * 21 * FRAME);
        assert_eq!(world.position, position, "it stays put");
    }

    #[test]
    fn the_pipas_count_their_bias_and_scale() {
        let lm = Lm {
            altitude: 0.0,
            pipa_bias: [0.0, 0.004, -0.005],
            pipa_scale: [500.0, 0.0, 0.0],
            ..Lm::default()
        };
        let mut world = World::new(&lm);
        let frames = 600;
        let mut total = [0; 3];
        for frame in 1..=frames {
            let (pulses, _) = world.step(frame * FRAME);
            for axis in 0..3 {
                total[axis] += pulses[axis];
            }
        }
        #[allow(clippy::cast_precision_loss)]
        let t = frames as f64 * frame_seconds();
        let expected = [LUNAR_G * t * (1.0 - 500e-6), 0.004 * t, -0.005 * t].map(|dv| dv / PIPA_PULSE);
        for axis in 0..3 {
            assert!(
                (f64::from(total[axis]) - expected[axis]).abs() <= 1.0,
                "{total:?}, expected {expected:?}"
            );
        }
    }

    #[test]
    fn the_lr_ranges_along_its_beam_at_low_scale_below_2500_ft() {
        // Position 2, upright: the range beam is 20.38° off the vertical, from 3 m below.
        let world = World::new(&Lm::default());
        let lr = world.lr();
        let expected = 147.0 / 20.38_f64.to_radians().cos() / 0.3048;
        assert!((lr.range - expected).abs() < 1e-9, "{}", lr.range);
        assert!(lr.range_good && lr.velocity_good);
        let radar = world.radar();
        assert_eq!(radar.range, Some(476), "{expected} ft at 1.079 ft a count");
        assert_eq!(radar.velocity, [Some(12288); 3], "still");
        // Everything good, position 2, low scale: only position 1's bit stays set.
        assert_eq!(radar.discretes, Some(LR_POSITION_1));
    }

    #[test]
    fn above_2500_ft_the_range_is_at_high_scale() {
        let world = World::new(&Lm {
            altitude: 2000.0,
            ..Lm::default()
        });
        let range = 1997.0 / 20.38_f64.to_radians().cos() / 0.3048;
        let radar = world.radar();
        #[allow(clippy::cast_possible_truncation, clippy::cast_sign_loss)]
        let count = (range / 5.395) as u16;
        assert_eq!(radar.range, Some(count));
        assert_eq!(radar.discretes, Some(LR_POSITION_1 | LR_LOW_SCALE));
    }

    #[test]
    fn with_central_gravity_the_radar_sees_the_sphere_below() {
        // 2000 m up, 30° round the Moon from the origin, level with the local vertical: the
        // range is the flat case's, though X is far below 0.
        let angle = 30.0_f64.to_radians();
        let distance = MOON_RADIUS + 2000.0;
        let world = World::new(&Lm {
            position: Some([distance * angle.cos() - MOON_RADIUS, 0.0, -distance * angle.sin()]),
            attitude: [0.0, angle, 0.0],
            central: true,
            ..Lm::default()
        });
        assert!(world.position[0] < -100_000.0);
        let range = 1997.0 / 20.38_f64.to_radians().cos() / 0.3048;
        let radar = world.radar();
        #[allow(clippy::cast_possible_truncation, clippy::cast_sign_loss)]
        let count = (range / 5.395) as u16;
        assert_eq!(radar.range, Some(count));
        assert_eq!(Lm::parse("position 1 -2 3.5 m").unwrap().position, Some([1.0, -2.0, 3.5]));
    }

    #[test]
    fn out_of_range_the_data_is_bad() {
        for altitude in [5.0, 20_000.0] {
            let world = World::new(&Lm {
                altitude,
                ..Lm::default()
            });
            let lr = world.lr();
            assert!(!lr.range_good && !lr.velocity_good, "{altitude} m: {} ft", lr.range);
            assert_eq!(world.radar().discretes, Some(LR_DISCRETES & !LR_POSITION_2));
        }
    }

    #[test]
    fn the_velocity_beams_at_position_2() {
        // Descending at 3 m/s and moving 2 m/s along +Z: the beams tilt 6° about Y.
        let world = World::new(&Lm {
            velocity: [-3.0, 0.0, 2.0],
            ..Lm::default()
        });
        let lr = world.lr();
        let (s, c) = (-6.0_f64).to_radians().sin_cos();
        let expected = [-3.0 / 0.3048, 2.0 * s / 0.3048, 2.0 * c / 0.3048];
        for (got, want) in lr.velocity.iter().zip(expected) {
            assert!((got - want).abs() < 1e-9, "{:?}, expected {expected:?}", lr.velocity);
        }
        let radar = world.radar();
        #[allow(clippy::cast_possible_truncation, clippy::cast_sign_loss)]
        let counts = [0, 1, 2].map(|i| Some((12288.0 + expected[i] / LR_VELOCITY_FPS[i]) as u16));
        assert_eq!(radar.velocity, counts);
        assert!(radar.velocity[0].unwrap() > 12288, "descent counts up along X");
    }

    #[test]
    fn the_beams_turn_with_the_lm() {
        // Rolled 90° about X (the outer gimbal), body Y is the stable member's Z: the LR sees a
        // drift along Z as an upright LM sees one along Y, at the same range.
        let rolled = World::new(&Lm {
            attitude: [90f64.to_radians(), 0.0, 0.0],
            velocity: [-3.0, 0.0, 2.0],
            ..Lm::default()
        });
        let upright = World::new(&Lm {
            velocity: [-3.0, 2.0, 0.0],
            ..Lm::default()
        });
        let (a, b) = (rolled.lr(), upright.lr());
        assert!((a.range - b.range).abs() < 1e-9, "{a:?} {b:?}");
        assert!(close(a.velocity, b.velocity, 1e-9), "{a:?} {b:?}");
        // Upside down (180° about Y), the range beam points up: no range, data bad, and the
        // radar is above the reference point.
        let flipped = World::new(&Lm {
            attitude: [0.0, 180f64.to_radians(), 0.0],
            ..Lm::default()
        });
        let lr = flipped.lr();
        assert!(!lr.range_good && !lr.velocity_good, "{lr:?}");
    }

    #[test]
    fn the_antenna_moves_to_position_2_only_when_commanded() {
        let mut world = World::new(&Lm {
            antenna: Antenna::One,
            ..Lm::default()
        });
        assert_eq!(world.radar().discretes, Some(LR_POSITION_2));
        // At position 1 the range beam is 24° further from the vertical.
        let tilted = world.lr().range;
        assert!(tilted > World::new(&Lm::default()).lr().range);
        world.step(60 * FRAME);
        assert_eq!(world.antenna_angle, 24.0, "it stays without the command");
        world.antenna_command(0o10000);
        world.step(120 * FRAME);
        assert!((world.antenna_angle - (24.0 - 2.4 * 60.0 * frame_seconds())).abs() < 1e-9);
        let positions = |world: &World| world.radar().discretes.map(|bits| bits & (LR_POSITION_1 | LR_POSITION_2));
        assert_eq!(positions(&world), Some(LR_POSITION_1 | LR_POSITION_2), "moving");
        world.step(1200 * FRAME);
        assert_eq!(world.antenna_angle, 0.0);
        assert_eq!(
            positions(&world),
            Some(LR_POSITION_1),
            "it falls meanwhile, so only the positions"
        );
        world.antenna_command(0);
        world.step(1800 * FRAME);
        assert_eq!(world.antenna_angle, 0.0, "the rope can't send it back");
    }

    #[test]
    fn radar_commands_and_answers() {
        let radar = Radar {
            velocity: [Some(12288), None, Some(1)],
            range: Some(476),
            discretes: Some(0o40),
        };
        assert_eq!(radar.command(), "radar 12288 -1 1 476 40");
        assert_eq!(Radar::default().command(), "radar -1 -1 -1 -1");
        assert_eq!(
            Radar::parse("range 476, velocity 12288 12300 12200, discretes 400").unwrap(),
            Radar {
                velocity: [Some(12288), Some(12300), Some(12200)],
                range: Some(476),
                discretes: Some(0o400),
            }
        );
        assert!(Radar::parse("discretes 1").is_err());
        assert!(Radar::parse("velocity 1 2").is_err());
        assert!(Radar::parse("bearing 3").is_err());
        assert_eq!(Lm::parse("antenna 1").unwrap().antenna, Antenna::One);
        assert!(Lm::parse("antenna 3").is_err());
    }
}

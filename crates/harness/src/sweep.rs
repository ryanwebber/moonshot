//! A GOJAM sweep: many runs of one program in parallel, each forcing a restart at one instruction,
//! chosen from an undisturbed run's trace ([`Script::traced`]).
//!
//! A GOJAM at a cycle comes at the first instruction at or after it, so every cycle in one
//! instruction gives the same run: a sweep runs one GOJAM an instruction, at most. By default it
//! samples by place in the code: one GOJAM at each address the program executes, at one of the
//! times it does drawn with a seeded generator, and the instructions around each label hit (see
//! [`plan`]). The seed comes from the sweep's name, so `cargo test` runs the same GOJAMs each
//! time; `MOONSHOT_SWEEP_SEED=N` picks another, and `MOONSHOT_SWEEP=random` a new one each sweep.
//! `MOONSHOT_SWEEP=full` runs every instruction. See docs/testing.md.

use std::{
    collections::BTreeMap,
    fmt,
    ops::Range,
    sync::{
        Condvar, Mutex,
        atomic::{AtomicUsize, Ordering},
    },
    thread,
    time::{SystemTime, UNIX_EPOCH},
};

use crate::{Observation, Place, rng::Rng};

/// A sampled sweep also takes the instruction at each label hit and `AROUND` either side of it.
pub const AROUND: usize = 1;

/// The runtime's labels where restarts are decided: the end of the restart walk, a save and the
/// own-word tests either side of it, a sleep, the scheduler choosing a job, the timer list, a task
/// and a job ending, the restart window, a select's merge of a pending walk's stops, its step of a
/// row and its catch-ups. A sampled sweep takes the instructions either side of each hit of these
/// too.
pub const NEAR: [&str; 15] = [
    "RSTGO", "SAVE", "OWNWORD", "SLEEPJOB", "CHANJOB", "TMRLINK", "T3RUPT", "TASKOVER", "ENDOFJOB", "RSTWIN", "SELDO", "SELDCLR",
    "SELCATCH", "CHJSTEP", "SELMWORD",
];

/// Which instructions a sweep restarts at, from `MOONSHOT_SWEEP` and `MOONSHOT_SWEEP_SEED`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Mode {
    /// Every instruction: `MOONSHOT_SWEEP=full`.
    Full,
    /// A sample by place, drawn with this seed.
    Sample(u64),
}

impl Mode {
    /// The mode for the sweep called `name`: by default a sample with a seed made from the name.
    /// Panics on a `MOONSHOT_SWEEP` other than `full` or `random`, or a seed that isn't a number,
    /// so a mistyped replay can't pass by running another sample.
    pub fn from_env(name: &str) -> Self {
        let sweep = std::env::var("MOONSHOT_SWEEP").ok();
        let seed = std::env::var("MOONSHOT_SWEEP_SEED").ok().map(|seed| {
            seed.parse()
                .unwrap_or_else(|_| panic!("MOONSHOT_SWEEP_SEED={seed} isn't a number from 0 to 2^64-1"))
        });
        match (sweep.as_deref(), seed) {
            (Some("full"), _) => Self::Full,
            (None, Some(seed)) => Self::Sample(seed),
            (None, None) => Self::Sample(fnv1a(name)),
            (Some("random"), _) => {
                let now = SystemTime::now().duration_since(UNIX_EPOCH).unwrap_or_default();
                Self::Sample(fnv1a(name) ^ Rng::new(now.as_nanos() as u64).next_u64())
            }
            (Some(other), _) => panic!("MOONSHOT_SWEEP={other}: it takes `full` or `random`, or unset"),
        }
    }
}

fn fnv1a(text: &str) -> u64 {
    text.bytes().fold(0xcbf2_9ce4_8422_2325, |hash, byte| {
        (hash ^ u64::from(byte)).wrapping_mul(0x100_0000_01b3)
    })
}

/// The GOJAMs a sweep forces, one a run.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Sweep {
    pub mode: Mode,
    /// The cycles to force them at, in order: each one an instruction's.
    pub cycles: Vec<u64>,
    /// How many instructions the undisturbed run began in the swept range.
    pub instructions: usize,
    /// How many addresses those instructions were at.
    pub places: usize,
    pub range: Range<u64>,
}

impl fmt::Display for Sweep {
    /// `sweeping 412 of the 3080 instructions (at 640 addresses) in 1..6162, seed 17`, with how
    /// to replay the seed.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Range { start, end } = self.range;
        write!(
            f,
            "sweeping {} of the {} instructions (at {} addresses) in {start}..{end}",
            self.cycles.len(),
            self.instructions,
            self.places
        )?;
        match self.mode {
            Mode::Full => write!(f, ", all of them"),
            Mode::Sample(seed) => write!(f, ", seed {seed} (MOONSHOT_SWEEP_SEED={seed} replays it)"),
        }
    }
}

/// The GOJAMs of a sweep in `mode` over the cycles in `range`, from `clean`, an undisturbed run
/// with a trace and the label hits worth sweeping near. Every instruction in `range` with
/// [`Mode::Full`]; otherwise one instruction at each address, drawn with the seed, the
/// instructions around each hit ([`AROUND`]), and the instruction at or after each cycle of
/// `always` (a program's `restart-at:` lines).
pub fn plan(mode: Mode, range: Range<u64>, clean: &Observation, always: &[u64]) -> Sweep {
    let mut steps: Vec<_> = clean.trace.iter().filter(|step| range.contains(&step.cycle)).collect();
    steps.dedup_by_key(|step| step.cycle);
    let mut by_place: BTreeMap<Place, Vec<u64>> = BTreeMap::new();
    for step in &steps {
        by_place.entry(step.place).or_default().push(step.cycle);
    }
    let all: Vec<u64> = steps.iter().map(|step| step.cycle).collect();
    let hits: Vec<u64> = clean.hits.iter().map(|hit| hit.cycle).collect();
    let cycles = match mode {
        Mode::Full => all.clone(),
        Mode::Sample(seed) => sample(&all, &by_place, &hits, always, seed),
    };
    Sweep {
        mode,
        cycles,
        instructions: all.len(),
        places: by_place.len(),
        range,
    }
}

fn sample(all: &[u64], by_place: &BTreeMap<Place, Vec<u64>>, hits: &[u64], always: &[u64], seed: u64) -> Vec<u64> {
    let mut rng = Rng::new(seed);
    let mut chosen: Vec<u64> = by_place
        .values()
        .map(|cycles| cycles[rng.below(cycles.len() as u64) as usize])
        .collect();
    for &hit in hits {
        let at = all.partition_point(|&cycle| cycle < hit);
        chosen.extend(&all[at.saturating_sub(AROUND)..(at + AROUND + 1).min(all.len())]);
    }
    chosen.extend(always.iter().filter_map(|&at| all.iter().find(|&&cycle| cycle >= at)));
    chosen.sort_unstable();
    chosen.dedup();
    chosen
}

/// Calls `run` once for each of `cycles`, on one thread per core, and returns the results in cycle
/// order. Runs across every sweep in the process share the cores: tests run in parallel, and more
/// yaAGCs running than cores cost more in switching between them than they gain.
pub fn each<T: Send>(cycles: &[u64], run: impl Fn(u64) -> T + Sync) -> Vec<(u64, T)> {
    let threads = cores().min(cycles.len());
    let next = AtomicUsize::new(0);
    let mut results: Vec<(u64, T)> = thread::scope(|scope| {
        let workers: Vec<_> = (0..threads)
            .map(|_| {
                scope.spawn(|| {
                    let mut done = Vec::new();
                    while let Some(&cycle) = cycles.get(next.fetch_add(1, Ordering::Relaxed)) {
                        let _slot = Slot::take();
                        done.push((cycle, run(cycle)));
                    }
                    done
                })
            })
            .collect();
        workers
            .into_iter()
            .flat_map(|worker| worker.join().expect("a sweep thread panicked"))
            .collect()
    });
    results.sort_by_key(|(cycle, _)| *cycle);
    results
}

fn cores() -> usize {
    thread::available_parallelism().map_or(1, |n| n.get())
}

/// One of the process's [`cores`] runs at once, held while the run lasts.
struct Slot;

static FREE: (Mutex<Option<usize>>, Condvar) = (Mutex::new(None), Condvar::new());

impl Slot {
    fn take() -> Self {
        let (free, freed) = &FREE;
        let mut free = free.lock().unwrap();
        loop {
            let left = free.get_or_insert_with(cores);
            if *left > 0 {
                *left -= 1;
                return Slot;
            }
            free = freed.wait(free).unwrap();
        }
    }
}

impl Drop for Slot {
    fn drop(&mut self) {
        let (free, freed) = &FREE;
        *free.lock().unwrap().as_mut().expect("a slot was taken") += 1;
        freed.notify_one();
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::Step;

    #[test]
    fn runs_each_cycle_once_in_order() {
        let cycles: Vec<u64> = (10..1010).rev().collect();
        let results = each(&cycles, |cycle| cycle * 2);
        assert_eq!(results.len(), 1000);
        assert!(
            results
                .iter()
                .zip(10..)
                .all(|(&(cycle, doubled), expected)| cycle == expected && doubled == cycle * 2)
        );
    }

    #[test]
    fn no_cycles_run_nothing() {
        assert!(each(&[], |_| -> u64 { unreachable!() }).is_empty());
    }

    /// A loop of two instructions, at 0o2000 and 0o2001, run ten times from cycle 10, two cycles
    /// an instruction.
    fn looped() -> (Vec<u64>, BTreeMap<Place, Vec<u64>>) {
        let all: Vec<u64> = (0..20).map(|i| 10 + 2 * i).collect();
        let mut by_place = BTreeMap::new();
        for (i, &cycle) in all.iter().enumerate() {
            let place = Place {
                bank: 2,
                z: 0o2000 + i as u16 % 2,
            };
            by_place.entry(place).or_insert_with(Vec::new).push(cycle);
        }
        (all, by_place)
    }

    #[test]
    fn a_sample_takes_each_place_once() {
        let (all, by_place) = looped();
        let chosen = sample(&all, &by_place, &[], &[], 7);
        assert_eq!(chosen.len(), by_place.len());
        for place in by_place.values() {
            assert_eq!(place.iter().filter(|cycle| chosen.contains(cycle)).count(), 1);
        }
        assert_eq!(chosen, sample(&all, &by_place, &[], &[], 7), "a seed gives one sample");
        let draws: Vec<_> = (0..8).map(|seed| sample(&all, &by_place, &[], &[], seed)).collect();
        assert!(draws.iter().any(|draw| *draw != draws[0]), "seeds draw different times");
    }

    #[test]
    fn a_sample_takes_the_instructions_around_a_hit_and_each_always() {
        let (all, by_place) = looped();
        let chosen = sample(&all, &by_place, &[30, 10], &[33, 1000], 7);
        for cycle in [10, 12, 28, 30, 32, 34] {
            assert!(
                chosen.contains(&cycle),
                "{cycle} is around a hit at 10 or 30, or at or after 33"
            );
        }
    }

    /// The `looped` program as an undisturbed run: its trace, with the first instruction logged
    /// twice as a breakpoint's resume does, and a hit at cycle 30.
    fn clean() -> Observation {
        let (_, by_place) = looped();
        let mut trace: Vec<Step> = by_place
            .iter()
            .flat_map(|(&place, cycles)| cycles.iter().map(move |&cycle| Step { cycle, place }))
            .collect();
        trace.sort_by_key(|step| step.cycle);
        trace.insert(0, trace[0]);
        Observation {
            trace,
            hits: vec![crate::oracle::Hit {
                label: "RSTGO".into(),
                cycle: 30,
                timers: 0,
            }],
            ..Observation::default()
        }
    }

    #[test]
    fn a_full_plan_takes_every_instruction_in_the_range_once() {
        let sweep = plan(Mode::Full, 12..40, &clean(), &[]);
        assert_eq!(sweep.cycles, (12..40).step_by(2).collect::<Vec<_>>());
        assert_eq!((sweep.instructions, sweep.places), (14, 2));
        let sweep = plan(Mode::Full, 0..100, &clean(), &[]);
        assert_eq!(sweep.cycles.len(), 20, "the repeated first instruction counts once");
    }

    #[test]
    fn a_sampled_plan_takes_each_place_the_hit_and_each_always() {
        let sweep = plan(Mode::Sample(3), 0..100, &clean(), &[45]);
        let (all, by_place) = looped();
        assert_eq!(sweep.cycles, sample(&all, &by_place, &[30], &[45], 3));
        assert_eq!((sweep.instructions, sweep.places), (20, 2));
    }
}

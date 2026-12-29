//! A GOJAM sweep: many runs of one program in parallel, each forcing a restart at one instruction,
//! chosen from an undisturbed run's trace ([`Script::traced`]).
//!
//! A GOJAM at a cycle comes at the first instruction at or after it, so every cycle in one
//! instruction gives the same run: a sweep runs one GOJAM an instruction, at most. By default it
//! samples by place in the code: for each address the program executes, the first and last
//! times it does and [`PICKS`] more drawn with a seeded generator, and every instruction near a
//! label hit (see [`plan`]). The seed comes from the sweep's name, so `cargo test` runs the same
//! GOJAMs each time; `MOONSHOT_SWEEP_SEED=N` picks another, and `MOONSHOT_SWEEP=random` a new one
//! each sweep. `MOONSHOT_SWEEP=full` runs every instruction. See docs/testing.md.

use std::{
    collections::BTreeMap,
    fmt,
    ops::Range,
    sync::atomic::{AtomicUsize, Ordering},
    thread,
    time::{SystemTime, UNIX_EPOCH},
};

use crate::{Observation, Place, rng::Rng};

/// How many times, besides the first and the last, a sampled sweep restarts at each address.
pub const PICKS: usize = 2;
/// A sampled sweep also takes every instruction from `BEFORE` cycles before a label hit to `AFTER`
/// cycles after it.
pub const BEFORE: u64 = 4;
pub const AFTER: u64 = 4;

/// The runtime's labels where restarts are decided: the end of the restart walk, a save and the
/// own-word tests either side of it, a sleep, the scheduler choosing a job, the timer list, a task
/// and a job ending. A sampled sweep takes the instructions either side of each hit of these too.
pub const NEAR: [&str; 9] = [
    "RSTGO", "SAVE", "OWNWORD", "SLEEPJOB", "CHANJOB", "TMRLINK", "T3RUPT", "TASKOVER", "ENDOFJOB",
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
    pub fn from_env(name: &str) -> Self {
        let sweep = std::env::var("MOONSHOT_SWEEP").unwrap_or_default();
        if sweep == "full" {
            return Self::Full;
        }
        if let Some(seed) = std::env::var("MOONSHOT_SWEEP_SEED").ok().and_then(|seed| seed.parse().ok()) {
            return Self::Sample(seed);
        }
        let mut seed = fnv1a(name);
        if sweep == "random" {
            let now = SystemTime::now().duration_since(UNIX_EPOCH).unwrap_or_default();
            seed ^= Rng::new(now.as_nanos() as u64).next_u64();
        }
        Self::Sample(seed)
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
    /// The instructions the undisturbed run began in the swept range, and at how many addresses.
    pub instructions: usize,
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

/// The GOJAMs of the sweep called `name` over the cycles in `range`, from `clean`, an undisturbed
/// run with a trace and the label hits worth sweeping near. Every instruction in `range` with
/// [`Mode::Full`]; otherwise, for each address, the first and last instructions there and
/// [`PICKS`] more, every instruction near a hit, and the instruction at or after each cycle of
/// `always` (a program's `restart-at:` lines).
pub fn plan(name: &str, range: Range<u64>, clean: &Observation, always: &[u64]) -> Sweep {
    let mode = Mode::from_env(name);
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
    let mut chosen = Vec::new();
    for cycles in by_place.values() {
        let [first, middle @ .., last] = &cycles[..] else {
            chosen.extend(cycles); // run there once
            continue;
        };
        chosen.extend([*first, *last]);
        let mut middle = middle.to_vec();
        for _ in 0..PICKS.min(middle.len()) {
            chosen.push(middle.swap_remove(rng.below(middle.len() as u64) as usize));
        }
    }
    chosen.extend(all.iter().filter(|&&cycle| {
        hits.iter()
            .any(|&hit| hit.saturating_sub(BEFORE) <= cycle && cycle <= hit + AFTER)
    }));
    chosen.extend(always.iter().filter_map(|&at| all.iter().find(|&&cycle| cycle >= at)));
    chosen.sort_unstable();
    chosen.dedup();
    chosen
}

/// Calls `run` once for each cycle in `cycles`, on one thread per core, and returns the results in
/// cycle order.
pub fn each_cycle<T: Send>(cycles: Range<u64>, run: impl Fn(u64) -> T + Sync) -> Vec<(u64, T)> {
    each(&cycles.collect::<Vec<_>>(), run)
}

/// Calls `run` once for each of `cycles`, on one thread per core, and returns the results in cycle
/// order.
pub fn each<T: Send>(cycles: &[u64], run: impl Fn(u64) -> T + Sync) -> Vec<(u64, T)> {
    let threads = thread::available_parallelism().map_or(1, |n| n.get());
    let next = AtomicUsize::new(0);
    let mut results: Vec<(u64, T)> = thread::scope(|scope| {
        let workers: Vec<_> = (0..threads)
            .map(|_| {
                scope.spawn(|| {
                    let mut done = Vec::new();
                    while let Some(&cycle) = cycles.get(next.fetch_add(1, Ordering::Relaxed)) {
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn runs_every_cycle_once_in_order() {
        let results = each_cycle(10..1010, |cycle| cycle * 2);
        assert_eq!(results.len(), 1000);
        assert!(
            results
                .iter()
                .zip(10..)
                .all(|(&(cycle, doubled), expected)| cycle == expected && doubled == cycle * 2)
        );
    }

    #[test]
    fn an_empty_range_runs_nothing() {
        assert!(each_cycle(5..5, |_| -> u64 { unreachable!() }).is_empty());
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
    fn a_sample_takes_each_place_first_last_and_picks() {
        let (all, by_place) = looped();
        let chosen = sample(&all, &by_place, &[], &[], 7);
        assert_eq!(chosen.len(), 2 * (2 + PICKS));
        for place in by_place.values() {
            let taken: Vec<_> = place.iter().filter(|cycle| chosen.contains(cycle)).collect();
            assert_eq!(taken.len(), 2 + PICKS);
            assert!(taken.contains(&place.first().unwrap()) && taken.contains(&place.last().unwrap()));
        }
        assert_eq!(chosen, sample(&all, &by_place, &[], &[], 7), "a seed gives one sample");
    }

    #[test]
    fn a_sample_takes_every_instruction_near_a_hit_and_each_always() {
        let (all, by_place) = looped();
        let chosen = sample(&all, &by_place, &[30], &[33, 1000], 7);
        for cycle in [26, 28, 30, 32, 34] {
            assert!(chosen.contains(&cycle), "{cycle} is near the hit at 30, or at or after 33");
        }
    }

    #[test]
    fn a_place_hit_once_or_twice_is_taken_each_time() {
        let all = vec![5, 9];
        let by_place = BTreeMap::from([
            (Place { bank: 0, z: 0o4000 }, vec![5]),
            (Place { bank: 0, z: 0o4001 }, vec![9]),
        ]);
        assert_eq!(sample(&all, &by_place, &[], &[], 1), [5, 9]);
    }
}

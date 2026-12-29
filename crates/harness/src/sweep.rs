//! Many runs of one program in parallel, one for each cycle in a range: for a GOJAM sweep, which
//! forces a restart at every instruction in turn.
//!
//! A full sweep runs every cycle. By default a sweep runs a sample instead: every `STRIDE`th cycle,
//! and every cycle near a label hit (see [`cycles`]). `MOONSHOT_SWEEP=full` runs every cycle; CI
//! sets it.

use std::{
    ops::Range,
    sync::atomic::{AtomicUsize, Ordering},
    thread,
};

/// Without `MOONSHOT_SWEEP=full`, a sweep runs every `STRIDE`th cycle...
pub const STRIDE: u64 = 64;
/// ...and every cycle from `BEFORE` cycles before a label hit to `AFTER` cycles after it. It's a
/// smoke test for the edit-test loop; the full sweep, in CI, is the proof.
pub const BEFORE: u64 = 4;
pub const AFTER: u64 = 4;

/// The runtime's labels where restarts are decided: the end of the restart walk, a save and the
/// own-word tests either side of it, a sleep, the scheduler choosing a job, the timer list, a task
/// and a job ending. A sampled sweep takes the cycles either side of each hit of these too.
pub const NEAR: [&str; 9] = [
    "RSTGO", "SAVE", "OWNWORD", "SLEEPJOB", "CHANJOB", "TMRLINK", "T3RUPT", "TASKOVER", "ENDOFJOB",
];

/// Whether `MOONSHOT_SWEEP=full` asks for every cycle.
pub fn full() -> bool {
    std::env::var("MOONSHOT_SWEEP").is_ok_and(|value| value == "full")
}

/// The cycles to sweep in `range`: all of them with `MOONSHOT_SWEEP=full`, otherwise every
/// `STRIDE`th one and those near each cycle in `hits` (a clean run's label hits, so that the code
/// at those labels, such as a save routine, is swept cycle by cycle).
pub fn cycles(range: Range<u64>, hits: &[u64]) -> Vec<u64> {
    if full() {
        range.collect()
    } else {
        sample(range, STRIDE, hits, BEFORE, AFTER)
    }
}

fn sample(range: Range<u64>, stride: u64, hits: &[u64], before: u64, after: u64) -> Vec<u64> {
    range
        .clone()
        .filter(|cycle| {
            (cycle - range.start) % stride == 0
                || hits
                    .iter()
                    .any(|&hit| hit.saturating_sub(before) <= *cycle && *cycle <= hit + after)
        })
        .collect()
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

    #[test]
    fn a_sample_takes_the_stride_and_every_cycle_near_a_hit() {
        let chosen = sample(1..100, 10, &[2, 50], 1, 3);
        assert_eq!(chosen, [1, 2, 3, 4, 5, 11, 21, 31, 41, 49, 50, 51, 52, 53, 61, 71, 81, 91]);
    }
}

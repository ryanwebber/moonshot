//! Many runs of one program in parallel, one for each cycle in a range: for a GOJAM sweep, which
//! forces a restart at every instruction in turn.

use std::{
    ops::Range,
    sync::atomic::{AtomicU64, Ordering},
    thread,
};

/// Calls `run` once for each cycle in `cycles`, on one thread per core, and returns the results in
/// cycle order.
pub fn each_cycle<T: Send>(cycles: Range<u64>, run: impl Fn(u64) -> T + Sync) -> Vec<(u64, T)> {
    let threads = thread::available_parallelism().map_or(1, |n| n.get());
    let next = AtomicU64::new(cycles.start);
    let mut results: Vec<(u64, T)> = thread::scope(|scope| {
        let workers: Vec<_> = (0..threads)
            .map(|_| {
                scope.spawn(|| {
                    let mut done = Vec::new();
                    loop {
                        let cycle = next.fetch_add(1, Ordering::Relaxed);
                        if cycle >= cycles.end {
                            return done;
                        }
                        done.push((cycle, run(cycle)));
                    }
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
}

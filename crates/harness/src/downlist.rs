//! The telemetry downlist as NASSP receives it: each DOWNRUPT, one word pair on channels 034 and
//! 035, with the word order code in channel 013 bit 7 (runtime/downlink.agc, docs/nassp.md 2).

use std::collections::HashSet;

use crate::Observation;

/// The first channel of a pair (DNTM1).
pub const DNTM1: u16 = 0o34;
/// The second channel of a pair (DNTM2).
pub const DNTM2: u16 = 0o35;
/// The channel that holds the word order code, in bit 7.
pub const WORD_ORDER_CHANNEL: u16 = 0o13;
/// The list's ID pair: CS DNLSTCOD for the LM descent and ascent list (4), and LOWIDCOD.
pub const ID: [u16; 2] = [0o77773, 0o77340];
/// The pairs in a list, the ID's among them.
pub const SLOTS: usize = 99;

/// One pair, at the cycle of its channel 034 write.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Pair {
    pub cycle: u64,
    pub words: [u16; 2],
    /// Channel 013 bit 7 when it went out: 0 for the ID and for TIME2/TIME1.
    pub order: bool,
}

/// The pairs a run sent, in order: each channel 034 write with the channel 035 write after it.
/// One with no channel 035 write after it, the run's last, is left out, and so are a GOJAM's
/// writes, which zero both channels on one cycle, as no code can: that drops a pair the GOJAM
/// cut after its first word too. (The GOJAM's cycle is a few before the restart the harness
/// sees, at `GOJAM`.)
#[must_use]
pub fn pairs(observation: &Observation) -> Vec<Pair> {
    let cycles = |channel| -> HashSet<u64> {
        observation
            .io
            .iter()
            .filter(|w| w.channel == channel)
            .map(|w| w.cycle)
            .collect()
    };
    let resets: HashSet<u64> = cycles(DNTM1).intersection(&cycles(DNTM2)).copied().collect();
    let mut pairs = Vec::new();
    let (mut order, mut first) = (false, None);
    for write in &observation.io {
        if resets.contains(&write.cycle) {
            first = None;
            continue;
        }
        match write.channel {
            WORD_ORDER_CHANNEL => order = write.value & 0o100 != 0,
            DNTM1 => first = Some((write.cycle, write.value, order)),
            DNTM2 => {
                if let Some((cycle, word, order)) = first.take() {
                    pairs.push(Pair {
                        cycle,
                        words: [word, write.value],
                        order,
                    });
                }
            }
            _ => {}
        }
    }
    pairs
}

/// The whole lists in `pairs`: each from an ID pair to the pair before the next ID.
#[must_use]
pub fn lists(pairs: &[Pair]) -> Vec<&[Pair]> {
    let ids: Vec<usize> = (0..pairs.len()).filter(|&i| pairs[i].words == ID).collect();
    ids.windows(2).map(|w| &pairs[w[0]..w[1]]).collect()
}

//! The DSKY as a test sees it: keys pressed on channel 015, and what channel 010 lit.
//!
//! A test presses keys with a key script, `V35E` say ([`parse_keys`]), which [`Script::keys`]
//! injects one every [`KEY_INTERVAL`] seconds from [`FIRST_KEY`] on, each raising KEYRUPT1. The
//! display is the relays the program's writes to channel 010 left set ([`Display::from_writes`]):
//! each write names a relay word in bits 15-12 and sets that row's relays from bits 11-1, as the
//! real DSKY latched them (Luminary's T4RUPT, `DSPOUT`).
//!
//! [`Script::keys`]: crate::Script::keys

use std::fmt;

use crate::oracle::IoWrite;

/// When a key script's first key is pressed, in seconds of AGC time: after the fresh start.
pub const FIRST_KEY: f64 = 0.1;
/// The time between a key script's keys, in seconds: the crew's least gap, as the load check
/// takes it (runtime/interface.moon, KEYRUPT1). It leaves a restart time to flash again before
/// the next key: restart/dsky_flash_load.moon loses its second answer at 0.04 s.
pub const KEY_INTERVAL: f64 = 0.2;

/// The channel the keys come in on.
pub const KEY_CHANNEL: u16 = 0o15;
/// The channel the display goes out on.
pub const DISPLAY_CHANNEL: u16 = 0o10;

/// The channel PRO is on: bit 14, inverted (clear while it is held), which T4RUPT's tick reads
/// every 120 ms (runtime/pinball/pinball.agc, PINT4).
pub const PRO_CHANNEL: u16 = 0o32;
/// Channel 032 with PRO held, and released: yaAGC starts it at 077777, nothing held.
pub const PRO_HELD: u16 = 0o57777;
pub const PRO_RELEASED: u16 = 0o77777;
/// How long a script holds PRO, in seconds: past one 120 ms tick, so the tick sees it.
pub const PRO_HOLD: f64 = 0.15;

/// A DSKY key. All but PRO raise KEYRUPT1 with their code on channel 015; PRO is held on
/// channel 032 for [`PRO_HOLD`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Key {
    Proceed,
    Digit(u8),
    Verb,
    Noun,
    Plus,
    Minus,
    Enter,
    Clear,
    Reset,
    KeyRelease,
}

impl Key {
    /// Its 5-bit code on channel 015 (Luminary's `CHARIN2` table); PRO has none, and gives 0.
    #[must_use]
    pub fn code(self) -> u16 {
        match self {
            Key::Proceed => 0,
            Key::Digit(0) => 0o20,
            Key::Digit(d) => u16::from(d),
            Key::Verb => 0o21,
            Key::Reset => 0o22,
            Key::KeyRelease => 0o31,
            Key::Plus => 0o32,
            Key::Minus => 0o33,
            Key::Enter => 0o34,
            Key::Clear => 0o36,
            Key::Noun => 0o37,
        }
    }
}

/// Reads a key script: `V` VERB, `N` NOUN, `E` ENTR, `C` CLR, `R` RSET, `K` KEY REL, `P` PRO,
/// `+`, `-` and the digits, with spaces between them or not (`V35E`, `V21 N01 E 12345 E`).
pub fn parse_keys(text: &str) -> Result<Vec<Key>, String> {
    text.chars()
        .filter(|c| !c.is_whitespace())
        .map(|c| match c {
            '0'..='9' => Ok(Key::Digit(c as u8 - b'0')),
            'V' => Ok(Key::Verb),
            'N' => Ok(Key::Noun),
            'E' => Ok(Key::Enter),
            'C' => Ok(Key::Clear),
            'R' => Ok(Key::Reset),
            'K' => Ok(Key::KeyRelease),
            'P' => Ok(Key::Proceed),
            '+' => Ok(Key::Plus),
            '-' => Ok(Key::Minus),
            _ => Err(format!("`{c}` isn't a key: use V N E C R K P + - and digits")),
        })
        .collect()
}

/// The lamps of relay word 12 and of the runtime's lights word (`DSPTAB +11D`), by name and bit.
pub const LAMPS: [(&str, u16); 8] = [
    ("PRIODISP", 0o1),
    ("NODAP", 0o2),
    ("VEL", 0o4),
    ("NOATT", 0o10),
    ("ALT", 0o20),
    ("GIMBAL", 0o40),
    ("TRACKER", 0o200),
    ("PROG", 0o400),
];

/// The DSKY lights the computer drives itself, on channel 011 (`DSALMOUT`), by name and bit.
pub const CHANNEL_LIGHTS: [(&str, u16); 4] = [("UPLINK", 0o4), ("KEYREL", 0o20), ("FLASH", 0o40), ("OPRERR", 0o100)];

/// Reads lamp names (`PROG`, `PROG GIMBAL`; `none` for none) into their bits.
pub fn parse_lamps(text: &str) -> Result<u16, String> {
    parse_names(&LAMPS, text)
}

/// The names of the lamps `bits` lights, `none` for none.
#[must_use]
pub fn lamp_names(bits: u16) -> String {
    names(&LAMPS, bits)
}

/// Reads names from `table` (`none` for none) into their bits.
pub fn parse_names(table: &[(&str, u16)], text: &str) -> Result<u16, String> {
    let text = text.trim();
    if text == "none" {
        return Ok(0);
    }
    text.split_whitespace().try_fold(0, |bits, name| {
        table
            .iter()
            .find(|(lamp, _)| *lamp == name)
            .map(|(_, bit)| bits | bit)
            .ok_or_else(|| {
                let names: Vec<&str> = table.iter().map(|(lamp, _)| *lamp).collect();
                format!("`{name}` isn't a light: use {} or none", names.join(" "))
            })
    })
}

/// The names from `table` that `bits` lights, `none` for none.
#[must_use]
pub fn names(table: &[(&str, u16)], bits: u16) -> String {
    let names: Vec<&str> = table
        .iter()
        .filter(|(_, bit)| bits & bit != 0)
        .map(|(lamp, _)| *lamp)
        .collect();
    if names.is_empty() { "none".into() } else { names.join(" ") }
}

/// The relays of the DSKY's eleven digit rows, by relay word (1-11), and its lamps (relay word
/// 12). Each digit row is bit 11 (a sign, where the row has one) and two digits' relay codes,
/// bits 10-6 and 5-1.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct Display {
    rows: [u16; 12],
    /// Channel 010's relay word 12: bit 1 PRIO DISP, 2 NO DAP, 3 VEL, 4 NO ATT, 5 ALT, 6 GIMBAL
    /// LOCK, 8 TRACKER, 9 PROG.
    pub lamps: u16,
}

/// A digit's relay code (Luminary's `RELTAB`, low 5 bits), 0 to 9; 0 is a blank digit.
const DIGIT_CODES: [u16; 10] = [0o25, 0o03, 0o31, 0o33, 0o17, 0o36, 0o34, 0o23, 0o35, 0o37];

/// One of the DSKY's numbered fields.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Field {
    Prog,
    Verb,
    Noun,
    R1,
    R2,
    R3,
}

/// A digit's place: its relay word, and which half (true for bits 10-6).
type Digit = (usize, bool);

impl Field {
    pub fn parse(name: &str) -> Option<Self> {
        Some(match name {
            "PROG" => Field::Prog,
            "VERB" => Field::Verb,
            "NOUN" => Field::Noun,
            "R1" => Field::R1,
            "R2" => Field::R2,
            "R3" => Field::R3,
            _ => return None,
        })
    }

    /// Where its digits are, first digit first;
    /// and for a register, the relay words of its + and - signs (bit 11).
    fn layout(self) -> (&'static [Digit], Option<(usize, usize)>) {
        match self {
            Field::Prog => (&[(11, true), (11, false)], None),
            Field::Verb => (&[(10, true), (10, false)], None),
            Field::Noun => (&[(9, true), (9, false)], None),
            Field::R1 => (&[(8, false), (7, true), (7, false), (6, true), (6, false)], Some((7, 6))),
            Field::R2 => (&[(5, true), (5, false), (4, true), (4, false), (3, true)], Some((5, 4))),
            Field::R3 => (&[(3, false), (2, true), (2, false), (1, true), (1, false)], Some((2, 1))),
        }
    }
}

impl Display {
    /// The relays the writes to channel 010 left set: a write of relay word 0 sets nothing.
    pub fn from_writes<'a>(writes: impl IntoIterator<Item = &'a IoWrite>) -> Self {
        let mut display = Self::default();
        for write in writes.into_iter().filter(|w| w.channel == DISPLAY_CHANNEL) {
            match usize::from(write.value >> 11 & 0o17) {
                0 => {}
                word @ 1..=11 => display.rows[word] = write.value & 0o3777,
                12 => display.lamps = write.value & 0o3777,
                _ => {}
            }
        }
        display
    }

    /// What a field shows: its digits, `_` for a blank one and `?` for a code that isn't a digit;
    /// a register's sign first, `+`, `-`, `_` when neither is lit or `?` when both are.
    #[must_use]
    pub fn field(&self, field: Field) -> String {
        let (digits, signs) = field.layout();
        let mut text = String::new();
        if let Some((plus, minus)) = signs {
            let lit = |word: usize| self.rows[word] & 0o2000 != 0;
            text.push(match (lit(plus), lit(minus)) {
                (true, false) => '+',
                (false, true) => '-',
                (false, false) => '_',
                (true, true) => '?',
            });
        }
        for &(word, high) in digits {
            let code = if high {
                self.rows[word] >> 5 & 0o37
            } else {
                self.rows[word] & 0o37
            };
            text.push(match code {
                0 => '_',
                code => DIGIT_CODES
                    .iter()
                    .position(|&c| c == code)
                    .map_or('?', |d| char::from(b'0' + d as u8)),
            });
        }
        text
    }
}

impl fmt::Display for Display {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "PROG {} VERB {} NOUN {} R1 {} R2 {} R3 {} lamps {:04o}",
            self.field(Field::Prog),
            self.field(Field::Verb),
            self.field(Field::Noun),
            self.field(Field::R1),
            self.field(Field::R2),
            self.field(Field::R3),
            self.lamps
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn write(value: u16) -> IoWrite {
        IoWrite {
            cycle: 0,
            channel: DISPLAY_CHANNEL,
            value,
        }
    }

    /// Relay word `word`, sign bit `sign`, digits `left` and `right` (None for blank).
    fn row(word: u16, sign: bool, left: Option<usize>, right: Option<usize>) -> u16 {
        let code = |d: Option<usize>| d.map_or(0, |d| DIGIT_CODES[d]);
        word << 11 | u16::from(sign) << 10 | code(left) << 5 | code(right)
    }

    #[test]
    fn reads_keys() {
        assert_eq!(
            parse_keys("V35E").unwrap(),
            [Key::Verb, Key::Digit(3), Key::Digit(5), Key::Enter]
        );
        assert_eq!(
            parse_keys("V21 N01 E +0 C R K")
                .unwrap()
                .iter()
                .map(|k| k.code())
                .collect::<Vec<_>>(),
            [0o21, 2, 1, 0o37, 0o20, 1, 0o34, 0o32, 0o20, 0o36, 0o22, 0o31]
        );
        assert_eq!(parse_keys("V33P").unwrap()[3], Key::Proceed);
        assert!(parse_keys("V3X").is_err());
    }

    #[test]
    fn reads_lamps() {
        assert_eq!(parse_lamps("PROG").unwrap(), 0o400);
        assert_eq!(parse_lamps(" PROG GIMBAL ").unwrap(), 0o440);
        assert_eq!(parse_lamps("none").unwrap(), 0);
        assert!(parse_lamps("PRO").is_err());
        assert_eq!(lamp_names(0o450), "NOATT GIMBAL PROG");
        assert_eq!(lamp_names(0), "none");
    }

    #[test]
    fn decodes_the_rows() {
        let writes = [
            row(11, false, Some(6), Some(3)),
            row(10, false, Some(3), Some(5)),
            row(9, false, Some(1), Some(6)),
            row(8, false, None, Some(1)),
            row(7, true, Some(2), Some(3)),
            row(6, false, Some(4), Some(5)),
            row(5, false, Some(0), Some(0)),
            row(4, true, Some(0), Some(9)),
            row(3, false, Some(9), None),
            // Relay word 0 sets nothing.
            0o1777,
            12 << 11 | 0o400,
        ];
        let display = Display::from_writes(&writes.map(write));
        assert_eq!(
            display.to_string(),
            "PROG 63 VERB 35 NOUN 16 R1 +12345 R2 -00099 R3 ______ lamps 0400"
        );
        // A later write of a row replaces it.
        let blank = Display::from_writes(&[writes[0], row(11, false, None, None)].map(write));
        assert_eq!(blank.field(Field::Prog), "__");
        assert_eq!(blank.field(Field::R1), "______");
    }
}

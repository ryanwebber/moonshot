use std::fmt;

/// One 15-bit AGC word. Signed values are ones' complement, so there are two zeros.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Word(u16);

impl Word {
    pub const MASK: u16 = 0o77777;
    const SIGN: u16 = 0o40000;

    pub const PLUS_ZERO: Word = Word(0);
    pub const MINUS_ZERO: Word = Word(Self::MASK);

    /// The largest magnitude a single-precision word holds, 2^14 - 1.
    pub const MAX_MAGNITUDE: i16 = 0o37777;

    #[must_use]
    pub const fn from_bits(bits: u16) -> Self {
        Self(bits & Self::MASK)
    }

    /// The ones'-complement word for `value`, or `None` if its magnitude doesn't fit.
    #[must_use]
    pub fn from_i16(value: i16) -> Option<Self> {
        if value.unsigned_abs() > Self::MAX_MAGNITUDE as u16 {
            None
        } else if value >= 0 {
            Some(Self(value as u16))
        } else {
            Some(Self(!value.unsigned_abs() & Self::MASK))
        }
    }

    #[must_use]
    pub fn bits(self) -> u16 {
        self.0
    }

    pub fn parse_octal(text: &str) -> Result<Self, String> {
        let bits = u16::from_str_radix(text, 8).map_err(|_| format!("{text:?} isn't an octal number"))?;
        if bits > Self::MASK {
            return Err(format!("{text:?} doesn't fit in 15 bits"));
        }
        Ok(Self(bits))
    }

    /// The word as a ones'-complement integer. Both zeros read as 0; use `is_negative_zero` to
    /// tell them apart.
    #[must_use]
    pub fn as_i16(self) -> i16 {
        if self.0 & Self::SIGN == 0 {
            self.0 as i16
        } else {
            -((!self.0 & Self::MASK) as i16)
        }
    }

    #[must_use]
    pub fn is_negative_zero(self) -> bool {
        self.0 == Self::MASK
    }

    /// Whether the sign bit is set, which it is for −0 too.
    pub fn is_negative(self) -> bool {
        self.0 & Self::SIGN != 0
    }

    /// The magnitude, 0 to 2^14 − 1, for either zero too.
    pub fn magnitude(self) -> u16 {
        if self.is_negative() { !self.0 & Self::MASK } else { self.0 }
    }

    /// The word with this magnitude and sign; `negative` with a zero magnitude gives −0.
    ///
    /// Panics if `magnitude` is more than 14 bits: callers compute it from words.
    pub fn from_magnitude(magnitude: u16, negative: bool) -> Self {
        assert!(
            magnitude <= Self::MAX_MAGNITUDE as u16,
            "magnitude {magnitude} doesn't fit a word"
        );
        if negative {
            Self(!magnitude & Self::MASK)
        } else {
            Self(magnitude)
        }
    }
}

impl fmt::Display for Word {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.is_negative_zero() {
            write!(f, "-0 (octal {:05o})", self.0)
        } else {
            write!(f, "{} (octal {:05o})", self.as_i16(), self.0)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn ones_complement_decoding() {
        assert_eq!(Word::parse_octal("02322").unwrap().as_i16(), 1234);
        assert_eq!(Word::parse_octal("0").unwrap().as_i16(), 0);
        assert_eq!(Word::parse_octal("077776").unwrap().as_i16(), -1);
        assert_eq!(Word::parse_octal("037777").unwrap().as_i16(), 16383);
        assert_eq!(Word::parse_octal("040000").unwrap().as_i16(), -16383);

        let negative_zero = Word::parse_octal("077777").unwrap();
        assert_eq!(negative_zero.as_i16(), 0);
        assert!(negative_zero.is_negative_zero());

        assert!(Word::parse_octal("0100000").is_err());
        assert!(Word::parse_octal("9").is_err());
    }

    #[test]
    fn encodes_ones_complement() {
        for value in [0, 1, -1, 1234, -1234, 16383, -16383] {
            assert_eq!(Word::from_i16(value).unwrap().as_i16(), value);
        }
        assert_eq!(Word::from_i16(-1).unwrap().bits(), 0o77776);
        assert_eq!(Word::from_i16(16384), None);
        assert_eq!(Word::from_i16(-16384), None);
    }
}

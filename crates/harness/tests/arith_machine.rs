//! `agc::arith::machine` against yaAGC: each arithmetic instruction on random operands, with
//! every register and word it leaves compared bit for bit. And `agc::interp`'s routines, which
//! are built on it: each runs the runtime's own code, taken from runtime/luminary.
//!
//! The model is the compiler's constant folder and the differential tests' oracle, so a bug in
//! it could hide in both. This test is what guards against that (architecture section 10).
//! `MOONSHOT_SEED` picks another seed and `MOONSHOT_CASES` how many cases each instruction gets
//! (at most 80, which is what fits one program).

use std::fmt::Write as _;

use agc::{
    Word,
    arith::machine::{self, DoubleWord, Pair, Register},
    interp,
};
use harness::{Oracle, Script, Toolchain, WorkDir, YaAgc, rng::Rng};

const SKIP_AGC_ENV: &str = "MOONSHOT_SKIP_AGC";
const SEED_ENV: &str = "MOONSHOT_SEED";
const CASES_ENV: &str = "MOONSHOT_CASES";
/// What fits: the longest case (DAS, 11 words of code) in one bank.
const MAX_CASES: usize = 80;
/// A fixed bank's 1024 words, less the last two, which yaYUL fills with the bank's checksum.
const BANK_WORDS: usize = 1022;
/// The code around the cases: the GOJAM and interrupt vectors (44 words), START and EXIT.
const FRAME_WORDS: usize = 47;

/// The instructions under test.
#[derive(Debug, Clone, Copy)]
enum Instruction {
    Ad,
    Su,
    Cs,
    Mp,
    Dv,
    Das,
    Dca,
    Dcs,
    /// The interpreter's `DMPSUB`, on any words in MPAC and at ADDRWD.
    Dmp,
    /// The interpreter's `DDV`, on any words in MPAC and BUF.
    Ddv,
    /// The interpreter's `DOT`, on any words in MPAC's vector and at ADDRWD.
    Dot,
    /// The interpreter's `VXV`, on any words in MPAC's vector and at ADDRWD.
    Vxv,
    /// The interpreter's `MXV` and `VXM`, on any words in MPAC's vector and the matrix at
    /// ADDRWD.
    Mxv,
    /// The interpreter's `VAD` and `VSU`, on any words in MPAC's vector and at ADDRWD.
    Vad,
    /// The interpreter's `VXSC` with a vector in MPAC, on any words there and at ADDRWD.
    Vxsc,
    /// The interpreter's `ABVAL`, `VSQSUB` then `SQRT`, on vectors of every size.
    Abval,
    /// The interpreter's `UNIT`, on vectors of every size, zero ones too.
    Unit,
}

impl Instruction {
    /// The cases that fit a bank, the longest case's code with the frame's.
    fn max_cases(self) -> usize {
        match self {
            Instruction::Dmp => 70,
            Instruction::Ddv => 34,
            Instruction::Dot => 24,
            Instruction::Vxv => 16,
            Instruction::Mxv => 16,
            Instruction::Vad => 24,
            Instruction::Vxsc => 24,
            Instruction::Abval => 28,
            Instruction::Unit => 16,
            _ => MAX_CASES,
        }
    }
}

#[test]
fn ad() {
    check(Instruction::Ad);
}

#[test]
fn su() {
    check(Instruction::Su);
}

#[test]
fn cs() {
    check(Instruction::Cs);
}

#[test]
fn mp() {
    check(Instruction::Mp);
}

#[test]
fn dv() {
    check(Instruction::Dv);
}

#[test]
fn das() {
    check(Instruction::Das);
}

#[test]
fn dca() {
    check(Instruction::Dca);
}

#[test]
fn dcs() {
    check(Instruction::Dcs);
}

#[test]
fn dmp() {
    check(Instruction::Dmp);
}

#[test]
fn ddv() {
    check(Instruction::Ddv);
}

#[test]
fn dot() {
    check(Instruction::Dot);
}

#[test]
fn vxv() {
    check(Instruction::Vxv);
}

#[test]
fn mxv() {
    check(Instruction::Mxv);
}

#[test]
fn vad() {
    check(Instruction::Vad);
}

#[test]
fn vxsc() {
    check(Instruction::Vxsc);
}

#[test]
fn abval() {
    check(Instruction::Abval);
}

#[test]
fn unit() {
    check(Instruction::Unit);
}

/// A program under construction: code in fixed bank 02, constants in bank 03, erasables for the
/// results, and what the model says each erasable holds at the end.
#[derive(Default)]
struct Program {
    code: String,
    code_words: usize,
    constants: String,
    constant_words: usize,
    erasable: String,
    /// Runtime routines the cases call, after the code.
    routines: String,
    expected: Vec<Expected>,
    labels: usize,
}

struct Expected {
    label: String,
    word: Word,
    case: String,
}

impl Program {
    fn label(&mut self, prefix: char) -> String {
        self.labels += 1;
        format!("{prefix}{:05}", self.labels)
    }

    fn op(&mut self, op: &str, operand: &str) {
        self.code_words += 1;
        writeln!(self.code, "\t\t{op}\t{operand}").unwrap();
    }

    fn extended(&mut self, op: &str, operand: &str) {
        self.op("EXTEND", "");
        self.op(op, operand);
    }

    fn constant(&mut self, word: Word) -> String {
        self.constant_words += 1;
        let label = self.label('K');
        writeln!(self.constants, "{label}\t\tOCT\t{:05o}", word.bits()).unwrap();
        label
    }

    fn double_constant(&mut self, words: DoubleWord) -> String {
        let label = self.constant(words.hi);
        self.constant(words.lo);
        label
    }

    fn erasable(&mut self) -> String {
        let label = self.label('E');
        writeln!(self.erasable, "{label}\t\tERASE").unwrap();
        label
    }

    /// A copy of `word` in erasable, for the instructions whose operand must be there.
    fn erasable_copy(&mut self, word: Word) -> String {
        let constant = self.constant(word);
        let copy = self.erasable();
        self.op("CA", &constant);
        self.op("TS", &copy);
        copy
    }

    fn expect(&mut self, label: String, word: Word, case: &str) {
        self.expected.push(Expected {
            label,
            word,
            case: case.to_string(),
        });
    }

    /// Saves A. `TS` stores it overflow-corrected and, on overflow, skips and leaves ±1, which
    /// the second store records. Together they pin all 16 bits.
    fn capture_a(&mut self, a: Register, case: &str) {
        let stored = self.erasable();
        let overflow = self.erasable();
        self.op("TS", &stored);
        self.op("CA", "ZERO");
        self.op("TS", &overflow);
        let ts = machine::ts(a);
        self.expect(stored, ts.stored, case);
        let indicator = if ts.skips { ts.a.corrected() } else { Word::PLUS_ZERO };
        self.expect(overflow, indicator, case);
    }

    /// Saves L (`LXCH` stores it overflow-corrected), then A.
    fn capture_pair(&mut self, pair: Pair, case: &str) {
        let l = self.erasable();
        self.op("LXCH", &l);
        self.expect(l, pair.l.corrected(), case);
        self.capture_a(pair.a, case);
    }

    fn source(&self) -> String {
        assert!(
            self.code_words + FRAME_WORDS + self.routines.lines().count() <= BANK_WORDS && self.constant_words < BANK_WORDS,
            "the program doesn't fit its banks: {} words of code, {} of constants",
            self.code_words,
            self.constant_words
        );
        let mut text = String::from("NEWJOB\t\t=\t67\n\t\tSETLOC\t100\n");
        text.push_str(&self.erasable);
        text.push_str("\n\t\tSETLOC\t4000\nGOJAM\t\tINHINT\n\t\tTCF\tSTART\n\t\tNOOP\n\t\tNOOP\n");
        // Every interrupt vector, so nothing unexpected runs into the code.
        for _ in 0..10 {
            text.push_str("\t\tRESUME\n\t\tNOOP\n\t\tNOOP\n\t\tNOOP\n");
        }
        text.push_str("START\t\tCA\tNEWJOB\n");
        text.push_str(&self.code);
        text.push_str("EXIT\t\tCA\tNEWJOB\n\t\tTCF\tEXIT\n");
        text.push_str(&self.routines);
        text.push_str("\n\t\tSETLOC\t6000\nZERO\t\tOCT\t0\n");
        text.push_str(&self.constants);
        text
    }
}

/// An operand: often one of the words where ones' complement is interesting, otherwise any word.
fn operand(rng: &mut Rng) -> Word {
    const SPECIAL: [u16; 10] = [0, 0o77777, 1, 0o77776, 0o37777, 0o40000, 0o20000, 0o57777, 0o37776, 0o40001];
    if rng.one_in(4) {
        Word::from_bits(*rng.pick(&SPECIAL))
    } else {
        Word::from_bits(rng.below(1 << 15) as u16)
    }
}

fn double(rng: &mut Rng) -> DoubleWord {
    DoubleWord {
        hi: operand(rng),
        lo: operand(rng),
    }
}

fn octal(words: DoubleWord) -> String {
    format!("{:05o},{:05o}", words.hi.bits(), words.lo.bits())
}

fn case(instruction: Instruction, program: &mut Program, rng: &mut Rng) {
    match instruction {
        Instruction::Ad => {
            let (x, y) = (operand(rng), operand(rng));
            let case = format!("{:05o} AD {:05o}", x.bits(), y.bits());
            let (kx, ky) = (program.constant(x), program.constant(y));
            program.op("CA", &kx);
            program.op("AD", &ky);
            program.capture_a(machine::ad(Register::load(x), y), &case);
        }
        Instruction::Su => {
            let (x, y) = (operand(rng), operand(rng));
            let case = format!("{:05o} SU {:05o}", x.bits(), y.bits());
            let ey = program.erasable_copy(y);
            let kx = program.constant(x);
            program.op("CA", &kx);
            program.extended("SU", &ey);
            program.capture_a(machine::su(Register::load(x), y), &case);
        }
        Instruction::Cs => {
            let y = operand(rng);
            let case = format!("CS {:05o}", y.bits());
            let ky = program.constant(y);
            program.op("CS", &ky);
            program.capture_a(machine::cs(y), &case);
        }
        Instruction::Mp => {
            let (x, y) = (operand(rng), operand(rng));
            let case = format!("{:05o} MP {:05o}", x.bits(), y.bits());
            let (kx, ky) = (program.constant(x), program.constant(y));
            program.op("CA", &kx);
            program.extended("MP", &ky);
            program.capture_pair(machine::mp(Register::load(x), y), &case);
        }
        Instruction::Dv => {
            let mut dividend = double(rng);
            let divisor = operand(rng);
            // Half the cases divide properly: |A| < |K|. The rest mostly make the AGC's nonsense.
            if rng.one_in(2) && divisor.magnitude() > 0 {
                let magnitude = rng.below(u64::from(divisor.magnitude())) as u16;
                dividend.hi = Word::from_magnitude(magnitude, rng.one_in(2));
            }
            let case = format!("{} DV {:05o}", octal(dividend), divisor.bits());
            let ed = program.erasable_copy(divisor);
            let kp = program.double_constant(dividend);
            program.extended("DCA", &kp);
            program.extended("DV", &ed);
            program.capture_pair(machine::dv(machine::dca(dividend), divisor), &case);
        }
        Instruction::Das => {
            let (augend, addend) = (double(rng), double(rng));
            let case = format!("{} DAS {}", octal(addend), octal(augend));
            let (ka, kb) = (program.double_constant(augend), program.double_constant(addend));
            let (hi, lo) = (program.erasable(), program.erasable());
            program.op("CA", &ka);
            program.op("TS", &hi);
            program.op("CA", &format!("{ka} +1"));
            program.op("TS", &lo);
            program.extended("DCA", &kb);
            program.op("DAS", &hi);
            let das = machine::das(machine::dca(addend), augend);
            program.expect(hi, das.stored.hi, &case);
            program.expect(lo, das.stored.lo, &case);
            program.capture_pair(
                Pair {
                    a: das.a,
                    l: Register::ZERO,
                },
                &case,
            );
        }
        Instruction::Dca | Instruction::Dcs => {
            let words = double(rng);
            let (mnemonic, pair) = match instruction {
                Instruction::Dca => ("DCA", machine::dca(words)),
                _ => ("DCS", machine::dcs(words)),
            };
            let case = format!("{mnemonic} {}", octal(words));
            let k = program.double_constant(words);
            program.extended(mnemonic, &k);
            program.capture_pair(pair, &case);
        }
        Instruction::Dmp => {
            if program.routines.is_empty() {
                program.routines = luminary_routine("DMPSUB", "TC\tQ");
                program
                    .erasable
                    .insert_str(0, "Q\t\t=\t2\nMPAC\t\tERASE\t+2\nMPTEMP\t\tERASE\nADDRWD\t\tERASE\n");
            }
            let (m, k) = (double(rng), double(rng));
            let case = format!("{} DMP {}", octal(m), octal(k));
            let km = program.double_constant(m);
            let kk = program.double_constant(k);
            program.constant_words += 1;
            let address = program.label('K');
            writeln!(program.constants, "{address}\t\tADRES\t{kk}").unwrap();
            program.extended("DCA", &km);
            program.op("DXCH", "MPAC");
            program.op("CAF", &address);
            program.op("TS", "ADDRWD");
            program.op("TC", "DMPSUB");
            let triple = interp::dmp(m, k);
            for (i, word) in triple.0.into_iter().enumerate() {
                let copy = program.erasable();
                program.op("CA", &format!("MPAC +{i}"));
                program.op("TS", &copy);
                program.expect(copy, word, &case);
            }
        }
        Instruction::Dot => {
            if program.routines.is_empty() {
                program.routines = luminary_routine("DMPSUB", "TC\tQ");
                program.routines.push_str(&luminary_routine("PREDOT", "TC\tOVERFLOW"));
                program.routines.push_str("\t\tTC\tDOTRET\n");
                program.routines.push_str(&luminary_routine("OVERFLOW", "TCF\tSETOVF2"));
                program.routines.push_str("SETOVF2\t\tTS\tOVFIND\n\t\tTC\tQ\n");
                program.erasable.insert_str(
                    0,
                    "A\t\t=\t0\nL\t\t=\t1\nQ\t\t=\t2\nMPAC\t\tERASE\t+6\nMPTEMP\t\tERASE\nADDRWD\t\tERASE\n\
                     BUF\t\tERASE\t+2\nDOTINC\t\tERASE\nDOTRET\t\tERASE\nOVFIND\t\tERASE\n",
                );
                // OVERFLOW's table: POSMAX, LIMITS (NEG1/2), BIT15.
                program.constants.insert_str(
                    0,
                    "POSMAX\t\tOCT\t37777\nLIMITS\t\tOCT\t57777\nBIT15\t\tOCT\t40000\nTWO\t\tOCT\t2\n",
                );
                program.constant_words += 4;
            }
            let (m, k) = (vector(rng), vector(rng));
            let case = format!("[{}] DOT [{}]", m.map(octal).join(" "), k.map(octal).join(" "));
            for (c, at) in m.iter().zip(["MPAC", "MPAC +3", "MPAC +5"]) {
                let km = program.double_constant(*c);
                program.extended("DCA", &km);
                program.op("DXCH", at);
            }
            let kk = program.double_constant(k[0]);
            program.double_constant(k[1]);
            program.double_constant(k[2]);
            program.constant_words += 1;
            let address = program.label('K');
            writeln!(program.constants, "{address}\t\tADRES\t{kk}").unwrap();
            program.op("CAF", &address);
            program.op("TS", "ADDRWD");
            program.op("CA", "ZERO");
            program.op("TS", "OVFIND");
            program.op("TC", "PREDOT");
            let dot = interp::dot(m, k);
            for (i, (from, word)) in ["MPAC", "MPAC +1", "MPAC +2", "OVFIND"]
                .into_iter()
                .zip(dot.mpac.0.into_iter().chain([dot.ovfind]))
                .enumerate()
            {
                let copy = program.erasable();
                program.op("CA", from);
                program.op("TS", &copy);
                program.expect(copy, word, &format!("{case} [{i}]"));
            }
        }
        Instruction::Vxv => {
            if program.routines.is_empty() {
                // VXV, with the routines it calls. DANZIG, the interpreter's next-op dispatch,
                // returns to the case instead.
                program.routines = luminary_routine("DMPSUB", "TC\tQ");
                program.routines.push_str(&luminary_routine("VXV", "TCF\tENDVXV"));
                program.routines.push_str(&luminary_routine("ENDVXV", "TCF\tDANZIG"));
                program.routines.push_str(&luminary_routine("OVERFLWZ", "TCF\tSETOVF2"));
                program.routines.push_str("SETOVF2\t\tTS\tOVFIND\n\t\tTC\tQ\n");
                program.routines.push_str("DANZIG\t\tINDEX\tVXVRET\n\t\tTCF\t0\n");
                program.erasable.insert_str(
                    0,
                    "A\t\t=\t0\nL\t\t=\t1\nQ\t\t=\t2\nMPAC\t\tERASE\t+6\nMPTEMP\t\tERASE\nADDRWD\t\tERASE\n\
                     BUF\t\tERASE\t+2\nVBUF\t\tERASE\t+5\nVXVRET\t\tERASE\nOVFIND\t\tERASE\n",
                );
                // OVERFLOW's table: POSMAX, LIMITS (NEG1/2), BIT15.
                program.constants.insert_str(
                    0,
                    "POSMAX\t\tOCT\t37777\nLIMITS\t\tOCT\t57777\nBIT15\t\tOCT\t40000\nTWO\t\tOCT\t2\n\
                     THREE\t\tOCT\t3\nFIVE\t\tOCT\t5\n",
                );
                program.constant_words += 6;
            }
            let (m, k) = (cross_vector(rng), cross_vector(rng));
            let case = format!("[{}] VXV [{}]", m.map(octal).join(" "), k.map(octal).join(" "));
            for (c, at) in m.iter().zip(["MPAC", "MPAC +3", "MPAC +5"]) {
                let km = program.double_constant(*c);
                program.extended("DCA", &km);
                program.op("DXCH", at);
            }
            let kk = program.double_constant(k[0]);
            program.double_constant(k[1]);
            program.double_constant(k[2]);
            let back = program.label('R');
            program.constant_words += 2;
            let address = program.label('K');
            writeln!(program.constants, "{address}\t\tADRES\t{kk}\n\t\tADRES\t{back}").unwrap();
            program.op("CAF", &address);
            program.op("TS", "ADDRWD");
            program.op("CAF", &format!("{address} +1"));
            program.op("TS", "VXVRET");
            program.op("CA", "ZERO");
            program.op("TS", "OVFIND");
            program.op("TCF", "VXV");
            program.code.push_str(&back);
            let cross = interp::vxv(m, k);
            let froms = [
                "MPAC", "MPAC +1", "MPAC +2", "MPAC +3", "MPAC +4", "MPAC +5", "MPAC +6", "OVFIND",
            ];
            for (i, (from, word)) in froms
                .into_iter()
                .zip(cross.mpac.into_iter().chain([cross.ovfind]))
                .enumerate()
            {
                let copy = program.erasable();
                program.op("CA", from);
                program.op("TS", &copy);
                program.expect(copy, word, &format!("{case} [{i}]"));
            }
        }
        Instruction::Mxv => {
            if program.routines.is_empty() {
                // MXV and VXM, with the routines they call. DANZIG returns to the case.
                program.routines = luminary_routine("DMPSUB", "TC\tQ");
                program.routines.push_str(&luminary_routine("PREDOT", "TC\tOVERFLOW"));
                program.routines.push_str("\t\tTC\tDOTRET\n");
                program.routines.push_str(&luminary_routine("OVERFLOW", "TCF\tSETOVF2"));
                program.routines.push_str("SETOVF2\t\tTS\tOVFIND\n\t\tTC\tQ\n");
                program.routines.push_str(&luminary_routine("MXV", "TCF\tDANZIG"));
                program.routines.push_str(&luminary_routine("MPACVBUF", "TC\tQ"));
                program.routines.push_str("DANZIG\t\tINDEX\tVXVRET\n\t\tTCF\t0\n");
                program.erasable.insert_str(
                    0,
                    "A\t\t=\t0\nL\t\t=\t1\nQ\t\t=\t2\nMPAC\t\tERASE\t+6\nMPTEMP\t\tERASE\nADDRWD\t\tERASE\n\
                     BUF\t\tERASE\t+2\nBUF2\t\tERASE\t+1\nVBUF\t\tERASE\t+5\nDOTINC\t\tERASE\nMATINC\t\tERASE\n\
                     DOTRET\t\tERASE\nVXVRET\t\tERASE\nOVFIND\t\tERASE\n",
                );
                // OVERFLOW's table: POSMAX, LIMITS (NEG1/2), BIT15; and MXV's and VXM's steps.
                program.constants.insert_str(
                    0,
                    "POSMAX\t\tOCT\t37777\nLIMITS\t\tOCT\t57777\nBIT15\t\tOCT\t40000\nTWO\t\tOCT\t2\n\
                     SIX\t\tOCT\t6\nTEN\t\tOCT\t12\n",
                );
                program.constant_words += 6;
            }
            let v = vector(rng);
            let m: [[DoubleWord; 3]; 3] = std::array::from_fn(|_| vector(rng));
            let columns = rng.one_in(2);
            let op = if columns { "VXM" } else { "MXV" };
            let rows = m.map(|row| row.map(octal).join(" "));
            let case = format!("[{}] {op} [{}]", v.map(octal).join(" "), rows.join("; "));
            for (c, at) in v.iter().zip(["MPAC", "MPAC +3", "MPAC +5"]) {
                let kv = program.double_constant(*c);
                program.extended("DCA", &kv);
                program.op("DXCH", at);
            }
            let first = program.double_constant(m[0][0]);
            for d in m.as_flattened().iter().skip(1) {
                program.double_constant(*d);
            }
            let back = program.label('R');
            program.constant_words += 2;
            let address = program.label('K');
            writeln!(program.constants, "{address}\t\tADRES\t{first}\n\t\tADRES\t{back}").unwrap();
            program.op("CAF", &address);
            program.op("TS", "ADDRWD");
            program.op("CAF", &format!("{address} +1"));
            program.op("TS", "VXVRET");
            program.op("CA", "ZERO");
            program.op("TS", "OVFIND");
            program.op("TCF", op);
            program.code.push_str(&back);
            let product = if columns { interp::vxm(m, v) } else { interp::mxv(m, v) };
            let froms = [
                "MPAC", "MPAC +1", "MPAC +2", "MPAC +3", "MPAC +4", "MPAC +5", "MPAC +6", "OVFIND",
            ];
            for (i, (from, word)) in froms
                .into_iter()
                .zip(product.mpac.into_iter().chain([product.ovfind]))
                .enumerate()
            {
                let copy = program.erasable();
                program.op("CA", from);
                program.op("TS", &copy);
                program.expect(copy, word, &format!("{case} [{i}]"));
            }
        }
        Instruction::Vad | Instruction::Vxsc => {
            let vad = matches!(instruction, Instruction::Vad);
            if program.routines.is_empty() {
                // The op, with the routines it calls. DANZIG, the interpreter's next-op dispatch,
                // returns to the case instead.
                if vad {
                    program.routines = luminary_routine("VSU", "TCF\tENDVXV");
                    program.routines.push_str(&luminary_routine("ENDVXV", "TCF\tDANZIG"));
                    program.routines.push_str(&luminary_routine("OVERFLWZ", "TCF\tSETOVF2"));
                } else {
                    program.routines = luminary_routine("DMPSUB", "TC\tQ");
                    // VROUND ends in SETOVF2.
                    program.routines.push_str(&luminary_routine("VROUND", "SETOVF2"));
                    program.routines.push_str("\t\tTC\tQ\n");
                    program.routines.push_str(&luminary_routine("VXSC", "TCF\tDANZIG"));
                    program.routines.push_str("DVXSC\t\tTCF\tDVXSC\n");
                }
                if vad {
                    program.routines.push_str("SETOVF2\t\tTS\tOVFIND\n\t\tTC\tQ\n");
                }
                program.routines.push_str("DANZIG\t\tINDEX\tVXVRET\n\t\tTCF\t0\n");
                program.erasable.insert_str(
                    0,
                    "A\t\t=\t0\nL\t\t=\t1\nQ\t\t=\t2\nLCHAN\t\tEQUALS\tL\nHISCALAR\tEQUALS\t3\n\
                     CHAN5\t\tEQUALS\t5\nMPAC\t\tERASE\t+6\nMPTEMP\t\tERASE\nADDRWD\t\tERASE\nBUF\t\tERASE\t+2\n\
                     MODE\t\tERASE\nVXVRET\t\tERASE\nOVFIND\t\tERASE\n",
                );
                // OVERFLOW's table: POSMAX, LIMITS (NEG1/2), BIT15; and VAD's DCA and DCS.
                program.constants.insert_str(
                    0,
                    "POSMAX\t\tOCT\t37777\nLIMITS\t\tOCT\t57777\nBIT15\t\tOCT\t40000\nTHREE\t\tOCT\t3\n\
                     FIVE\t\tOCT\t5\nPRIO30\t\tOCT\t30000\nNEGONE\t\tOCT\t77776\n",
                );
                program.constant_words += 7;
            }
            let m = cross_vector(rng);
            let subtract = vad && rng.one_in(2);
            let (k, words) = if vad {
                (cross_vector(rng), 3)
            } else {
                let s = if rng.one_in(2) { double(rng) } else { cross_vector(rng)[0] };
                ([s, s, s], 1)
            };
            let op = match (vad, subtract) {
                (true, false) => "VAD",
                (true, true) => "VSU",
                _ => "VXSC",
            };
            let case = format!(
                "[{}] {op} [{}]",
                m.map(octal).join(" "),
                k[..words].iter().map(|k| octal(*k)).collect::<Vec<_>>().join(" ")
            );
            for (c, at) in m.iter().zip(["MPAC", "MPAC +3", "MPAC +5"]) {
                let km = program.double_constant(*c);
                program.extended("DCA", &km);
                program.op("DXCH", at);
            }
            let kk = program.double_constant(k[0]);
            for k in &k[1..words] {
                program.double_constant(*k);
            }
            let back = program.label('R');
            program.constant_words += 2;
            let address = program.label('K');
            writeln!(program.constants, "{address}\t\tADRES\t{kk}\n\t\tADRES\t{back}").unwrap();
            program.op("CAF", &address);
            program.op("TS", "ADDRWD");
            program.op("CAF", &format!("{address} +1"));
            program.op("TS", "VXVRET");
            program.op("CA", "ZERO");
            program.op("TS", "OVFIND");
            program.op("TS", "MPAC +2");
            program.op("CAF", "NEGONE");
            program.op("TS", "MODE");
            program.op("TCF", op);
            program.code.push_str(&back);
            let got = if vad {
                interp::vad(m, k, subtract)
            } else {
                interp::vxsc(m, k[0])
            };
            let froms = [
                "MPAC", "MPAC +1", "MPAC +2", "MPAC +3", "MPAC +4", "MPAC +5", "MPAC +6", "OVFIND",
            ];
            for (i, (from, word)) in froms.into_iter().zip(got.mpac.into_iter().chain([got.ovfind])).enumerate() {
                let copy = program.erasable();
                program.op("CA", from);
                program.op("TS", &copy);
                program.expect(copy, word, &format!("{case} [{i}]"));
            }
        }
        Instruction::Abval => {
            if program.routines.is_empty() {
                // ABVAL and SQRT, with the routines they call. DANZIG, the interpreter's next-op
                // dispatch, returns to the case instead; SQRTABRT's POODOO1 and the rounding
                // and right shifts SQRT can't take loop, so the program doesn't reach EXIT.
                program.routines = luminary_routine("ABVAL\t", "TCF\tMPACSHR");
                program.routines.push_str(&luminary_routine("DSQSUB", "TCF\tENDDOT"));
                program.routines.push_str(&luminary_routine("ENDDOT", "TC\tOVERFLOW"));
                program.routines.push_str("\t\tTC\tDOTRET\n");
                program.routines.push_str(&luminary_routine("OVERFLOW", "TCF\tSETOVF2"));
                program.routines.push_str("SETOVF2\t\tTS\tOVFIND\n\t\tTC\tQ\n");
                program.routines.push_str(&luminary_routine("SQRTSUB", "TCF\tARGLO"));
                program.routines.push_str(&luminary_routine("GENSCR", "TCF\tDANZIG"));
                program.routines.push_str(&luminary_routine("DOSSHFT", "TCF\tMPACSHR"));
                program.routines.push_str(&luminary_routine("MPACSHR", "TCF\tDANZIG"));
                for stub in ["POODOO1", "ROUNDSUB", "RIGHTR"] {
                    writeln!(program.routines, "{stub}\t\tTCF\t{stub}").unwrap();
                }
                program.routines.push_str("DANZIG\t\tINDEX\tVXVRET\n\t\tTCF\t0\n");
                program.erasable.insert_str(
                    0,
                    "A\t\t=\t0\nL\t\t=\t1\nQ\t\t=\t2\nSR\t\t=\t21\nCYL\t\t=\t22\nMPAC\t\tERASE\t+6\n\
                     MPTEMP\t\tERASE\nADDRWD\t\tERASE\nBUF\t\tERASE\t+2\nDOTRET\t\tERASE\nOVFIND\t\tERASE\n\
                     MODE\t\tERASE\nFIXLOC\t\tERASE\nLVSQUARE\tERASE\t+1\nLOC\t\tERASE\t+1\nVXVRET\t\tERASE\n",
                );
                // OVERFLOW's table: POSMAX, LIMITS and BIT15, the start of the bit table that
                // SQRT's shifts index; and SQRT's constants.
                let bits: String = (1..=15)
                    .rev()
                    .map(|n| format!("BIT{n}\t\tOCT\t{:05o}\n", 1 << (n - 1)))
                    .collect();
                program.constants.insert_str(
                    0,
                    &format!(
                        "POSMAX\t\tOCT\t37777\nLIMITS\t\tOCT\t57777\n{bits}SEVEN\t\tOCT\t7\nNEGONE\t\tOCT\t77776\n\
                         NEG12\t\tDEC\t-12\n-1/2+2\t\tOCT\t60001\nQUARTER\t\t=\tBIT13\nHALF\t\t=\tBIT14\n\
                         SLOPELO\t\tDEC\t.8324\nBIASHI\t\tDEC\t.4192 B-1\nBIASLO\t\tDEC\t.2974 B-1\n"
                    ),
                );
                program.constant_words += 2 + 15 + 6;
            }
            // Any words; big components, so the square overflows; and components of every
            // size, down to ones whose square is all in MPAC+2 or below it.
            let m = match rng.below(4) {
                0 => std::array::from_fn(|_| double(rng)),
                1 => cross_vector(rng),
                _ => {
                    let shift = rng.below(29);
                    std::array::from_fn(|_| {
                        let size = (rng.below(1 << 28) >> shift) as i64;
                        agreeing(if rng.one_in(2) { -size } else { size })
                    })
                }
            };
            let case = format!("ABVAL [{}]", m.map(octal).join(" "));
            for (c, at) in m.iter().zip(["MPAC", "MPAC +3", "MPAC +5"]) {
                let km = program.double_constant(*c);
                program.extended("DCA", &km);
                program.op("DXCH", at);
            }
            let back = program.label('R');
            program.constant_words += 1;
            let address = program.label('K');
            writeln!(program.constants, "{address}\t\tADRES\t{back}").unwrap();
            program.op("CAF", &address);
            program.op("TS", "VXVRET");
            program.op("CA", "ZERO");
            program.op("TS", "OVFIND");
            program.op("TS", "FIXLOC");
            program.op("TS", "ADDRWD");
            program.op("TCF", "ABVAL");
            program.code.push_str(&back);
            let got = interp::abval(m);
            for (i, (from, word)) in ["MPAC", "MPAC +1", "MPAC +2", "OVFIND"]
                .into_iter()
                .zip(got.mpac.0.into_iter().chain([got.ovfind]))
                .enumerate()
            {
                let copy = program.erasable();
                program.op("CA", from);
                program.op("TS", &copy);
                program.expect(copy, word, &format!("{case} [{i}]"));
            }
        }
        Instruction::Unit => {
            if program.routines.is_empty() {
                // UNIT, with the routines it calls: VSQSUB and SQRTSUB as ABVAL has them, and
                // DDV's prologues, GENDDV and FINALDV. DANZIG returns to the case; MAXDV, which
                // UNIT never reaches (MAXDVSW is −1), and SQRTABRT's POODOO1 loop.
                program.routines = luminary_routine("VECAGREE", "TCF\tMAXTEST -1");
                program.routines.push_str(&luminary_routine("UMPAC+", "TCF\tMAXTEST -1"));
                program.routines.push_str(&luminary_routine("ALSIGNAG", "COM"));
                program.routines.push_str("\t\tTC\tQ\n");
                program.routines.push_str(&luminary_routine("MPACVBUF", "TC\tQ"));
                program.routines.push_str(&luminary_routine(" -21D", "CAF\tZERO"));
                program.routines.push_str("\t\tTC\tQ\n");
                program.routines.push_str(&luminary_routine("DVOVF", "TC\tDANZIG"));
                program.routines.push_str(&luminary_routine("VROTATEX", "TCF\tDANZIG"));
                program.routines.push_str(&luminary_routine("DSQSUB", "TCF\tENDDOT"));
                program.routines.push_str(&luminary_routine("ENDDOT", "TC\tOVERFLOW"));
                program.routines.push_str("\t\tTC\tDOTRET\n");
                program.routines.push_str(&luminary_routine("OVERFLOW", "TCF\tSETOVF2"));
                program.routines.push_str("SETOVF2\t\tTS\tOVFIND\n\t\tTC\tQ\n");
                program.routines.push_str(&luminary_routine("SQRTSUB", "TCF\tARGLO"));
                for stub in ["POODOO1", "MAXDV"] {
                    writeln!(program.routines, "{stub}\t\tTCF\t{stub}").unwrap();
                }
                program.routines.push_str("DANZIG\t\tINDEX\tVXVRET\n\t\tTCF\t0\n");
                program.erasable.insert_str(
                    0,
                    "A\t\t=\t0\nL\t\t=\t1\nQ\t\t=\t2\nSR\t\t=\t21\nCYL\t\t=\t22\nMPAC\t\tERASE\t+6\n\
                     MPTEMP\t\tERASE\nBUF\t\tERASE\t+2\nVBUF\t\tERASE\t+5\nDVSIGN\t\tERASE\nMAXDVSW\t\tERASE\n\
                     TEM1\t\tERASE\nDOTRET\t\tERASE\nOVFIND\t\tERASE\nFIXLOC\t\tERASE\nLVSQUARE\tERASE\t+1\n\
                     LV\t\tERASE\t+1\nLOC\t\tERASE\t+1\nVXVRET\t\tERASE\n",
                );
                let bits: String = (1..=15)
                    .rev()
                    .map(|n| format!("BIT{n}\t\tOCT\t{:05o}\n", 1 << (n - 1)))
                    .collect();
                program.constants.insert_str(
                    0,
                    &format!(
                        "POSMAX\t\tOCT\t37777\nLIMITS\t\tOCT\t57777\n{bits}SEVEN\t\tOCT\t7\nNEGONE\t\tOCT\t77776\n\
                         NEGMAX\t\tOCT\t40000\nONE\t\t=\tBIT1\nOCT15\t\tOCT\t15\nR1D1\t\tOCT\t16\nSRDDV\t\tDEC\t20\n\
                         -1/2+2\t\tOCT\t60001\nQUARTER\t\t=\tBIT13\nHALF\t\t=\tBIT14\nSLOPEHI\t\tDEC\t.5884\n\
                         SLOPELO\t\tDEC\t.8324\nBIASLO\t\tDEC\t.2974 B-1\n"
                    ),
                );
                program.constant_words += 2 + 15 + 10;
            }
            // Any words; big components, so the square overflows; components of every size,
            // down to ones whose square is all in MPAC+2 or below it, their zeros of either
            // sign; and zero vectors.
            let mut m = match rng.below(5) {
                0 => std::array::from_fn(|_| double(rng)),
                1 => cross_vector(rng),
                _ => {
                    let shift = rng.below(29);
                    std::array::from_fn(|_| {
                        let size = (rng.below(1 << 28) >> shift) as i64;
                        agreeing(if rng.one_in(2) { -size } else { size })
                    })
                }
            };
            for c in &mut m {
                for w in [&mut c.hi, &mut c.lo] {
                    if w.as_i16() == 0 && rng.one_in(2) {
                        *w = machine::negate(*w);
                    }
                }
            }
            let case = format!("UNIT [{}]", m.map(octal).join(" "));
            for (c, at) in m.iter().zip(["MPAC", "MPAC +3", "MPAC +5"]) {
                let km = program.double_constant(*c);
                program.extended("DCA", &km);
                program.op("DXCH", at);
            }
            let back = program.label('R');
            program.constant_words += 1;
            let address = program.label('K');
            writeln!(program.constants, "{address}\t\tADRES\t{back}").unwrap();
            program.op("CAF", &address);
            program.op("TS", "VXVRET");
            program.op("CA", "ZERO");
            program.op("TS", "OVFIND");
            program.op("TS", "FIXLOC");
            program.op("TS", "DVSIGN");
            program.op("TCF", "UNIT");
            program.code.push_str(&back);
            let got = interp::unit(m);
            // On overflow only OVFIND is the model's: MPAC is what DVOVF made of a stale DVSIGN.
            let froms: &[&str] = if got.overflow() {
                &["OVFIND"]
            } else {
                &[
                    "MPAC", "MPAC +1", "MPAC +2", "MPAC +3", "MPAC +4", "MPAC +5", "MPAC +6", "OVFIND",
                ]
            };
            let words: Vec<Word> = if got.overflow() {
                vec![got.ovfind]
            } else {
                got.mpac.into_iter().chain([got.ovfind]).collect()
            };
            for (i, (from, word)) in froms.iter().zip(words).enumerate() {
                let copy = program.erasable();
                program.op("CA", from);
                program.op("TS", &copy);
                program.expect(copy, word, &format!("{case} [{i}]"));
            }
        }
        Instruction::Ddv => {
            if program.routines.is_empty() {
                // The divide, with the routines it calls. DANZIG, the interpreter's next-op
                // dispatch, returns to the case instead.
                program.routines = luminary_routine("DDV/BDDV", "TCF\tENDMAXDV");
                program.routines.push_str(&luminary_routine("TPAGREE", "TCF\tARGZERO2"));
                program.routines.push_str(&luminary_routine("BRANCH", "TC\t2"));
                program.routines.push_str("DANZIG\t\tINDEX\tDDVRET\n\t\tTCF\t0\n");
                program.erasable.insert_str(
                    0,
                    "A\t\t=\t0\nL\t\t=\t1\nQ\t\t=\t2\nSR\t\t=\t21\nMPAC\t\tERASE\t+2\nBUF\t\tERASE\t+1\n\
                     BUF2\t\tERASE\t+1\nDVSIGN\t\tERASE\nDVNORMCT\tERASE\nMAXDVSW\t\tERASE\nOVFIND\t\tERASE\n\
                     DDVRET\t\tERASE\n",
                );
                program.constants.insert_str(
                    0,
                    "POSMAX\t\tOCT\t37777\nHALF\t\tOCT\t20000\nNEGONE\t\tOCT\t77776\nONE\t\tOCT\t1\n",
                );
                program.constant_words += 4;
            }
            let mut dividend = double(rng);
            let mut divisor = double(rng);
            // Half the cases are `dp`s as memory holds them, words agreeing in sign, with the
            // quotient in range, so most go through GENDDV rather than DVOVF.
            if rng.one_in(2) {
                let max = (1i64 << 28) - 1;
                // Divisors of every size, the small ones with a zero upper word among them.
                let size = 1 << (rng.below(28) + 1);
                let d = (rng.below(size.min(max as u64)) as i64 + 1) * if rng.one_in(2) { -1 } else { 1 };
                // Dividends of every size below it, too.
                let bound = d.unsigned_abs().min(1 << (rng.below(28) + 1));
                let n = (rng.below(bound) as i64) * if rng.one_in(2) { -1 } else { 1 };
                dividend = agreeing(n);
                divisor = agreeing(d);
            }
            let below = operand(rng);
            let case = format!("{}:{:05o} DDV {}", octal(dividend), below.bits(), octal(divisor));
            let kn = program.double_constant(dividend);
            let kb = program.constant(below);
            let kd = program.double_constant(divisor);
            program.extended("DCA", &kn);
            program.op("DXCH", "MPAC");
            program.op("CA", &kb);
            program.op("TS", "MPAC +2");
            program.extended("DCA", &kd);
            program.op("DXCH", "BUF");
            program.op("CA", "ZERO");
            program.op("TS", "OVFIND");
            let back = program.label('R');
            program.constant_words += 1;
            let address = program.label('K');
            writeln!(program.constants, "{address}\t\tADRES\t{back}").unwrap();
            program.op("CAF", &address);
            program.op("TS", "DDVRET");
            program.op("TCF", "DDV/BDDV");
            program.code.push_str(&back);
            let division = interp::ddv(interp::Triple([dividend.hi, dividend.lo, below]), divisor);
            let ovfind = Word::from_bits(u16::from(division.overflow));
            for (i, (from, word)) in ["MPAC", "MPAC +1", "MPAC +2", "OVFIND"]
                .into_iter()
                .zip(division.mpac.0.into_iter().chain([ovfind]))
                .enumerate()
            {
                let copy = program.erasable();
                program.op("CA", from);
                program.op("TS", &copy);
                program.expect(copy, word, &format!("{case} [{i}]"));
            }
        }
    }
}

/// A vector for `DOT`: any words, or components between a half and one with one sign, so the
/// sums overflow often.
fn vector(rng: &mut Rng) -> [DoubleWord; 3] {
    let big = rng.one_in(2);
    let negative = rng.one_in(2);
    std::array::from_fn(|_| {
        if big {
            let size = (1i64 << 27) + rng.below(1 << 27) as i64;
            agreeing(if negative { -size } else { size })
        } else {
            double(rng)
        }
    })
}

/// A vector for `VXV`: any words, or components between a half and one of any signs, so the
/// differences overflow often.
fn cross_vector(rng: &mut Rng) -> [DoubleWord; 3] {
    let big = rng.one_in(2);
    std::array::from_fn(|_| {
        if big {
            let size = (1i64 << 27) + rng.below(1 << 27) as i64;
            agreeing(if rng.one_in(2) { -size } else { size })
        } else {
            double(rng)
        }
    })
}

/// A `dp` value's two words, both carrying its sign.
fn agreeing(value: i64) -> DoubleWord {
    let negative = value < 0;
    let m = value.unsigned_abs();
    DoubleWord {
        hi: Word::from_magnitude((m >> 14) as u16, negative),
        lo: Word::from_magnitude((m & 0o37777) as u16, negative),
    }
}

/// The lines of runtime/luminary/INTERPRETER.agc from the one that defines `first` to the first
/// after it with `last`: one routine, as the runtime assembles it.
fn luminary_routine(first: &str, last: &str) -> String {
    let path = concat!(env!("CARGO_MANIFEST_DIR"), "/../../runtime/luminary/INTERPRETER.agc");
    let source = std::fs::read_to_string(path).unwrap();
    let mut lines = source.lines().skip_while(|line| !line.starts_with(first));
    let mut routine = String::new();
    for line in lines.by_ref() {
        // Only the instructions, so the bank check can count them as words.
        let code = line.split('#').next().unwrap_or("");
        if code.trim().is_empty() {
            continue;
        }
        routine.push_str(code.trim_end());
        routine.push('\n');
        if code.contains(last) {
            return routine;
        }
    }
    panic!("no {first} … {last} in {path}");
}

fn env_number(name: &str) -> Option<u64> {
    let text = std::env::var(name).ok()?;
    Some(text.parse().unwrap_or_else(|_| panic!("{name}={text} isn't a number")))
}

fn check(instruction: Instruction) {
    let toolchain = match Toolchain::locate() {
        Ok(toolchain) => toolchain,
        Err(_) if std::env::var_os(SKIP_AGC_ENV).is_some_and(|v| v == "1") => return,
        Err(e) => panic!("{e:#}\n\nTo skip the tests that need yaAGC, set {SKIP_AGC_ENV}=1."),
    };
    let seed = env_number(SEED_ENV).unwrap_or(0x1A6C) ^ instruction as u64;
    let cases = env_number(CASES_ENV).map_or(instruction.max_cases(), |n| (n as usize).min(instruction.max_cases()));

    let mut rng = Rng::new(seed);
    let mut program = Program::default();
    for _ in 0..cases {
        case(instruction, &mut program, &mut rng.fork());
    }

    let name = format!("arith_{instruction:?}").to_lowercase();
    let mut dir = WorkDir::new(&name).unwrap();
    let script = program
        .expected
        .iter()
        .fold(Script::to_exit().max_seconds(1.0), |script, expected| {
            script.read(&expected.label)
        });
    let observation = toolchain
        .assemble(&program.source(), &dir, &name)
        .and_then(|rope| YaAgc::new(toolchain).run(&rope, &script))
        .unwrap_or_else(|e| panic!("{e:#}\n(files kept in {})", dir.keep().display()));
    assert!(
        observation.exit.is_some(),
        "the program didn't reach EXIT\n{}",
        observation.transcript
    );

    let mismatches: Vec<String> = program
        .expected
        .iter()
        .filter_map(|expected| {
            let actual = observation.value(&expected.label).expect("every expected symbol is read");
            (actual != expected.word).then(|| {
                format!(
                    "{}: {} is {:05o} on yaAGC, {:05o} in the model",
                    expected.case,
                    expected.label,
                    actual.bits(),
                    expected.word.bits()
                )
            })
        })
        .collect();
    if !mismatches.is_empty() {
        panic!(
            "{} of {} words differ (seed {seed:#x}; program kept in {}):\n{}",
            mismatches.len(),
            program.expected.len(),
            dir.keep().display(),
            mismatches.join("\n")
        );
    }
}

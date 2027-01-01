# Proposal: program words on the downlist

Status: **accepted and built (1 Jan 2027)**, step 10e10. Reviewed by the toolchain coordinator,
one round; section 5 has what the review added, and section 6 the single words of step 10e11.
The language as built is semantics 9.5.

Since 10e4 the runtime sends Luminary's LM descent list (LMDSASDL, runtime/downlink.agc) a
word pair each DOWNRUPT. The slots that hold the runtime's words (REDOCTR, the CDUs, DSPTAB,
channels) send them; the slots that hold Luminary's navigation and guidance words (RN, VN,
RGU, TTF/8…) send zeros. This proposal lets a program fill those.

**Headline: a `downlist` block names, for each slot, the `var` (or a field of one) it sends.**

```moonshot
downlist {
    RN: nav.r,          // slots 50-52: the state vector's position
    VN: nav.v,          // 53-55
    PIPTIME: nav.at,    // 56
    RLS: RLS,           // 22-24: a pad var
    TTF8: ttf,          // 20: guidance's time to go
}
```

## 1. What it means

- **The list is the runtime's.** runtime/interface.moon names the slots a program may fill, as
  Luminary names them (`/` dropped: `TTF/8` is `TTF8`), each with its first slot and its pairs,
  or, in a slot that packs two single words, which word it is:

  ```moonshot
  extern downlist {
      TTF8: { slot: 20, pairs: 1 },
      RN: { slot: 50, pairs: 3 },
      CDUXD: { slot: 33, word: 1 },
      CDUYD: { slot: 33, word: 2 },
      …
  }
  ```

  A slot is a word pair, so `RN` is 6 words and `CDUXD` one. Which slots exist, and where they are in the list,
  is the runtime's choice; the compiler only checks names against this list (E0144).
- **A place is a module-level `var` or `pad var`, or a field of one**, as `nav.r` (a path of
  fields, no index). It has as many words as its pairs (E0142): a `dp` or `time` for one pair, a
  `vec` of `dp`s for three, one word (an `sp`, an `int`) for a single word. Its type is the program's; the words go out as they are.
- **Nothing is sent twice**: a slot is in at most one entry of the program's blocks (E0143). A
  block goes in any module, as a `pad var` does.
- **It reads what the saves committed.** DOWNRUPT reads the `var` itself, never a working copy,
  so it sees each value a writer committed at its last save. No pair is torn: a job's stores are
  its save's, which runs inhibited, and a task and PROGINIT run inhibited too. The pairs of a
  longer value go out 20 ms apart and can straddle a save, as Luminary's do.
- **A place is a reader, not a writer**: the one-writer rule (E0905) is as before. A `var` that
  only the downlist reads still gets its erasable.

## 2. What the compiler and the runtime do

- **The compiler (layout):** for each slot of `extern downlist`, it defines a symbol `DNSnnn`,
  slot nnn: the place's pair's address plus one, or 0 for a slot no block fills. It reserves no
  words and emits no code, but for a slot of single words that aren't one pair (section 6). Program vars are in unswitched
  erasable, 0270 to 01377, so a pair is two consecutive words that a `DCA` reads.
- **The runtime (policy):** `DNTAB`'s program slots are `GENADR DNSnnn`. An entry of +0 sends
  zeros and -0 TIME2/TIME1 (the codes swapped), so an unfilled slot needs no words. DNDATA reads
  a pair with `INDEX`/`DCA` directly, not through `EBANK`, so a pair may straddle an E bank's
  256-word boundary. Hand-written runtime tests include `runtime/downlist-none.agc`, which sets
  every `DNSnnn` to 0.
- **Cost:** DOWNRUPT's longest run is unchanged (the channel pairs').

## 3. Why not a stdlib call

`$downlist::put(slot, value)` each pass would copy the words into runtime buffers: erasable for
every slot, a call and its time in each writer, and a writer rule for the buffer. The block costs
nothing at run time beyond DOWNRUPT's read, and it needs no new rule for one writer.

## 4. Built with it

- examples/descent.moon sends RN, VN, PIPTIME, RLS, LEMMASS and TTF8 (GUIDE's time to go), and
  CDUXD, CDUYD and CDUZD; examples/p66.moon the CDUs and the DAP's OMEGAP, OMEGAQ and OMEGAR.
- tests/programs/downlist_words.moon, decoded by programs.rs's
  `the_downlist_sends_a_program_s_words` from the DOWNRUPT stream.
- Diagnostics: E0142 (words), E0143 (twice), E0144 (no such slot), each with an
  `err_downlist_*` program test.


## 5. The review

- **Torn pairs.** Since 8e a var with no working copy is still stored by its job's save, not in
  place (copies.rs); only a test mutation stores in place. The decode test pins it: FLIP writes a
  dp whose two words both differ, A then B, every 5 cs, and every pair TTF8 sends is A or B.
- **Unswitched erasable.** emit.rs asserts at compile time that the program's erasable ends at
  or below 01400, and E0818 keeps vars inside it; the decode test checks each `DNSnnn` is below
  01400 too.
- **Codes and kept vars.** E0142 to E0144 were free. The only pass that drops vars drops the
  stdlib's that no root touches, and it keeps a downlisted one; there is no dead-store pass on
  module vars. downlist_words.moon's `r` is read by nothing but the downlist.

## 6. Single words (10e11)

Luminary's DAP slots pack two single words: slot 31 is OMEGAP and OMEGAQ, 33 CDUXD and CDUYD,
32 OMEGAR and an unused word. interface.moon names each word (`word: 1` or `2`), and a program
fills them one at a time, with no new syntax. Slots 81 to 84 send what 31 to 34 do, as
Luminary's list repeats them.

- **A pair when it can be.** When a slot's two words are one var's consecutive words
  (`CDUXD: cdus.x, CDUYD: cdus.y`), or its first is filled and its second is a word Luminary
  doesn't use, `DNSnnn` is that pair's address +1, as for any pair.
- **A stub when not.** Otherwise (two vars, or one word of two left empty) the compiler writes
  `DNWnnn`, 5 words in bank 03 beside its job tables: `CA` the first word (`ZERO` for an empty
  one), `EXTEND`, `WRITE DNTM1`, `CA` the second, `TCF DNSEND2`; and `DNSnnn` is its address +1.
  That is fixed memory only in the programs that need it; still no erasable and no run-time
  code outside DOWNRUPT.
- **DNDATA tells them apart by bit 12**: a pair is below 01400, a stub at 06000 or above. It
  costs 6 words of bank 01, and the pair path and the stub's are both 23 mct from the dispatch,
  within the channels' 25: DOWNRUPT's cost is as before. The decode test measures it.
- yaYUL can't write an `ECADR` of a fixed address or a negative symbol, so DNTAB's entries are
  `GENADR`s.

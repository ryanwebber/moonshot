# Proposal: program words on the downlist

Status: **accepted and built (1 Jan 2027)**, step 10e10. Reviewed by the toolchain coordinator,
one round; section 5 has what the review added. The language as built is semantics 9.5.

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
  Luminary names them (`/` dropped: `TTF/8` is `TTF8`), each with its first slot and its pairs:

  ```moonshot
  extern downlist {
      TTF8: { slot: 20, pairs: 1 },
      RN: { slot: 50, pairs: 3 },
      …
  }
  ```

  A slot is a word pair, so `RN` is 6 words. Which slots exist, and where they are in the list,
  is the runtime's choice; the compiler only checks names against this list (E0144).
- **A place is a module-level `var` or `pad var`, or a field of one**, as `nav.r` (a path of
  fields, no index). It has as many words as its pairs (E0142): a `dp` or `time` for one pair, a
  `vec` of `dp`s for three. Its type is the program's; the words go out as they are.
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
  slot nnn: `ECADR`'s operand for the place's pair, the pair's address plus one, or 0 for a slot
  no block fills. It reserves no words and emits no code. Program vars are in unswitched
  erasable, 0270 to 01377, so a pair is two consecutive words that a `DCA` reads.
- **The runtime (policy):** `DNTAB`'s program slots are `ECADR DNSnnn`. An entry of +0 sends
  zeros and -0 TIME2/TIME1 (the codes swapped), so an unfilled slot needs no words. DNDATA reads
  a pair with `INDEX`/`DCA` directly, not through `EBANK`, so a pair may straddle an E bank's
  256-word boundary. Hand-written runtime tests include `runtime/downlist-none.agc`, which sets
  every `DNSnnn` to 0.
- **Cost:** DOWNRUPT's longest run is unchanged (the channel pairs'); the code is 2 words
  shorter.

## 3. Why not a stdlib call

`$downlist::put(slot, value)` each pass would copy the words into runtime buffers: erasable for
every slot, a call and its time in each writer, and a writer rule for the buffer. The block costs
nothing at run time beyond DOWNRUPT's read, and it needs no new rule for one writer.

## 4. Built with it

- examples/descent.moon sends RN, VN, PIPTIME, RLS, LEMMASS and TTF8 (GUIDE's time to go).
- tests/programs/downlist_words.moon, decoded by programs.rs's
  `the_downlist_sends_a_program_s_words` from the DOWNRUPT stream.
- Diagnostics: E0142 (words), E0143 (twice), E0144 (no such slot), each with an
  `err_downlist_*` program test.

Not in this step: the DAP's words (CDUXD, OMEGAP…), whose Luminary slots pack single words; a
slot is filled a pair at a time.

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

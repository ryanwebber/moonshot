# Copyright:	Public domain.
# Filename:	hardware.agc
# Purpose:	The hardware modules' runtime (docs/proposals/hardware.md): the ROD
#		switch's MARKRUPT, the ATT HOLD discrete, the RCS jets, the staged
#		throttle command, and their words, which FRESHGO (restart.agc)
#		zeroes on a fresh start. The PIPAs and CDUs need no runtime code:
#		the stdlib reads the counters with @asm.
#
#		MARKRUPT counts the ROD switch as Luminary's DESCBITS does
#		(LUNAR_LANDING_GUIDANCE_EQUATIONS.agc), +1 for bit 6 of channel 16
#		and -1 for bit 7, into RODCOUNT. It never zeroes it: $lm::rod_clicks
#		reads a running total, which wraps. A MARKRUPT with neither bit (a
#		mark, or a switch released) counts nothing: the runtime has no marks.
#
#		CALLING SEQUENCES
#			TC	ATTHOLD
#			...			(RETURNS HERE, +0 IN A IN ATT HOLD, BIT13 IN AUTO)
#
#			CA	CH5WORD
#			LXCH	CH6WORD
#			TC	SETJETS		(ANY CONTEXT, NO INHINT NEEDED)
#
#			CA	PULSES
#			TC	SETTHRST	(UNDER INHINT)
#
#			TCF	THRFIN		(ENDING A RESTART, IN PLACE OF TCF RELATCH)
#
#		SETTHRST sends the throttle the difference between the new command
#		and the journal, the command it last sent, in two steps (the
#		proposal's section 2). Step 1 computes THRUST's new value and the
#		journal's into THRW and THRJ, then sets THRPEND; step 2 stores them
#		and clears THRPEND. Step 2 only assigns, so THRFIN, which every
#		restart passes, finishes a staged command once more and harmlessly.
#		That holds only while nothing drains THRUST between the TS THRUST
#		and the clearing of THRPEND: NASSP's yaAGC (and the harness's, with
#		a world) drains the whole counter at the next instruction, so a
#		GOJAM there would have THRFIN send the drained step again. So
#		SETTHRST turns THRUST DRIVE (CHANNEL 14 BIT 4) off for the whole
#		stretch: the counter holds still, nothing is sent twice or lost, on
#		NASSP or the real LM, and tests/programs/restart/throttle_world.moon
#		sweeps it. A GOJAM clears channel 14 (RSTHW too), so THRFIN also runs
#		with the drive off. Both end in RELATCH, which turns it on again and
#		re-issues the engine's latch from ENGONFLG, unchanged.

		BLOCK	03
		SETLOC	FFTAG6
		BANK

		COUNT*	$$/HWARE

# CHANNEL 31 BIT 13 IS SET UNLESS THE MODE CONTROL SWITCH IS IN ATT HOLD: THE
# LOGIC IS INVERTED, AS LUMINARY 99 TESTS IT AT COUNT'EM (LUNAR_LANDING_GUIDANCE_
# EQUATIONS.AGC, LINE 1184: CAF BIT13; RAND CHAN31; BZF MEANS ATT HOLD).

ATTHOLD		CAF	BIT13
		EXTEND
		RAND	CHAN31
		TC	Q

# THE RCS JETS (DOCS/PROPOSALS/HARDWARE.MD 5.1): A SET BIT FIRES A JET. CHANNEL 5 HOLDS
# THE UP/DOWN JETS (PITCH AND ROLL), CHANNEL 6 THE FORE/AFT/SIDE ONES (YAW). THE WORDS
# ARE WRITTEN WHOLE, SO A JET NOT NAMED IS OFF. THE SELECTION IS THE STDLIB'S ($RCS); GOJAM
# CLEARS BOTH CHANNELS AND NOTHING WRITES THEM AGAIN BUT THE PROGRAM.

SETJETS		EXTEND			# THE CHANNEL 5 WORD IN A,
		WRITE	CHAN5
		LXCH	A		# THE CHANNEL 6 WORD IN L.
		EXTEND
		WRITE	CHAN6
		TC	Q

SETTHRST	TS	THRJ		# THE JOURNAL'S NEW VALUE.
		CS	BIT4		# THRUST DRIVE OFF: NOTHING DRAINS
		EXTEND			#   UNTIL THE COMMAND IS SENT.
		WAND	CHAN14
		CS	THRJRNL		# STEP 1: THE COUNTER'S NEW VALUE,
		AD	THRJ
		AD	THRUST		#   WITH WHAT IT HASN'T SENT YET.
		TS	THRW
		CAF	ONE
		TS	THRPEND		# STAGED.
		TCF	THRSTEP2

THRFIN		CCS	THRPEND		# A COMMAND STAGED WHEN THE RESTART CAME?
		TCF	THRSTEP2	# YES: ITS STEP 2.
		TCF	RELATCH		# NO.

THRSTEP2	CA	THRW		# STEP 2, THEN RELATCH, WHICH TURNS THRUST
		TS	THRUST		#   DRIVE ON AGAIN AND RETURNS.
		CA	THRJ
		TS	THRJRNL
		CAF	ZERO
		TS	THRPEND
		TCF	RELATCH

		BANK	01

		COUNT*	$$/HWARE

# ENTERED FROM THE KEYRUPT2 LEAD-IN, WHICH DID DXCH ARUPT, THEN XCH BBANK: SO IN A SWITCHED
# BANK, AS LUMINARY'S, TO SAVE FIXED-FIXED FOR WHAT A PROGRAM CALLS AND FOR ITS TABLES.

MARKRUPT	TS	BANKRUPT
		CAF	OCT140		# BITS 6 AND 7: THE ROD SWITCH.
		EXTEND
		RAND	NAVKEYIN
		EXTEND
		BZF	NOQRSM		# NEITHER: NOTHING TO COUNT.
		MASK	BIT7		# BIT 7 MEANS -1, BIT 6 +1, AS DESCBITS.
		CCS	A
		CS	TWO
		AD	ONE
		ADS	RODCOUNT
		TCF	NOQRSM

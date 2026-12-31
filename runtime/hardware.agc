# Copyright:	Public domain.
# Filename:	hardware.agc
# Purpose:	The hardware modules' runtime (docs/proposals/hardware.md): the ROD
#		switch's MARKRUPT, the ATT HOLD discrete, the staged throttle command,
#		and the zeroing of their words on a fresh start. The PIPAs and CDUs
#		need no runtime code: the stdlib reads the counters with @asm.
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
#			CA	PULSES
#			TC	SETTHRST	(UNDER INHINT)
#
#			TC	HWFRESH		(UNDER INHINT, ON A FRESH START)
#
#			TCF	THRFIN		(ENDING A RESTART, IN PLACE OF TCF RELATCH)
#
#		SETTHRST sends the throttle the difference between the new command
#		and the journal, the command it last sent, in two steps (the
#		proposal's section 2). Step 1 computes THRUST's new value and the
#		journal's into THRW and THRJ, then sets THRPEND; step 2 stores them
#		and clears THRPEND. Step 2 only assigns, so THRFIN, which every
#		restart passes, finishes a staged command once more and harmlessly: a
#		restart can't send a difference twice. The hardware drains THRUST
#		between instructions even under INHINT, so a pulse sent between the
#		AD THRUST and the TS THRUST is sent twice, as with Luminary's own
#		CA/AD/TS of THRUST, and so is one sent between the TS THRUST and a
#		GOJAM before step 2 clears THRPEND, which THRFIN redoes. The whole
#		stretch is 16 MCT, under the 26 MCT between two pulses at 3.2 KPPS:
#		at most one pulse. A restart clears THRUST DRIVE (GOJAM clears
#		channel 14, RSTHW too), so the counter holds still until RELATCH.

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

HWFRESH		CAF	ZERO
		TS	RODCOUNT
		TS	THRUST		# THE THROTTLE AS AT POWER-UP: NOTHING TO SEND,
		TS	THRJRNL		# AND NOTHING SENT.
		TS	THRPEND
		TC	Q

SETTHRST	TS	THRJ		# STEP 1: THE JOURNAL'S NEW VALUE,
		CS	THRJRNL
		AD	THRJ
		AD	THRUST		# THE COUNTER'S, WITH WHAT IT HASN'T SENT YET.
		TS	THRW
		CAF	ONE
		TS	THRPEND		# STAGED.
		CA	THRW		# STEP 2.
		TS	THRUST
		CA	THRJ
		TS	THRJRNL
		CAF	ZERO
		TS	THRPEND
		TC	Q

THRFIN		CCS	THRPEND		# A COMMAND STAGED WHEN THE RESTART CAME?
		TCF	+2
		TCF	RELATCH		# NO.
		CA	THRW		# YES: ITS STEP 2, THEN RELATCH.
		TS	THRUST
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

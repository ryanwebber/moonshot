# Copyright:	Public domain.
# Filename:	hardware.agc
# Purpose:	The hardware modules' runtime (docs/proposals/hardware.md): the ROD
#		switch's MARKRUPT, the ATT HOLD discrete, the RCS jets, the trim gimbal,
#		the staged throttle command, the landing radar's request, RADARUPT and
#		antenna, and their words, which FRESHGO (restart.agc) zeroes on a fresh
#		start. The PIPAs and CDUs need no runtime code: the stdlib reads the
#		counters with @asm.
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
#			CA	TRIMWORD	(CHANNEL 12 BITS 9-12)
#			TC	SETTRIM		(ANY CONTEXT, NO INHINT NEEDED)
#
#			CA	PULSES
#			TC	SETTHRST	(UNDER INHINT)
#
#			TCF	THRFIN		(ENDING A RESTART, IN PLACE OF TCF RELATCH)
#
#			CA	SELECT		(OCT 14-17: THE BEAM'S CODE, ACTIVITY BIT 4 SET)
#			TC	LRREQ		(A JOB, UNDER INHINT)
#			...			(RETURNS HERE, +0 IN A IF REFUSED, NONZERO IF ASKED)
#
#			TC	LRANT
#			...			(RETURNS HERE, CHANNEL 33 IN A: $LR READS THE ANTENNA)
#
#			CA	POSITION	(+0 FOR POSITION 1, BIT13 FOR 2)
#			TC	LRMOVE		(A JOB, UNDER INHINT)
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
#
#		The landing radar (the proposal's section 5.2, docs/nassp.md 2): LRREQ
#		selects a beam in channel 13 bits 1-3 and sets the activity bit 4, and
#		about 90 ms later the radar's RADARUPT has the reading in RNRAD and bit
#		4 clear. LRREQ refuses while bit 4 is set, one reading in flight; else
#		it zeroes LRSTAT, so no reading until this one, and snapshots channel
#		33. RADAREAD stores RNRAD, the select, the clock, the CDUs and channel
#		33 in LR33, then last LRSTAT, 1: a reading is in. It judges nothing: $lr
#		does, in the job, from LR33 and LRREQ33 (the data good bit at both, the
#		scale the same at both, as Luminary's SCALCHNG, the antenna at a
#		position, LRPOSCHK), which keeps the interrupt short. A GOJAM in
#		RADAREAD leaves LRSTAT +0, and a GOJAM with a reading in flight loses
#		it, as GOJAM clears channel 13 and the pending interrupt: the job's
#		rerun asks again. LRMOVE journals the antenna (channel 12 bit 13) in
#		LRPOSJ before writing it, and every restart writes it again (RSTHW2,
#		sched/restart.agc).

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

# THE DPS TRIM GIMBAL (GTS): CHANNEL 12 BITS 9/10 DRIVE PITCH +/-, 11/12 ROLL +/-, AT 0.2
# DEG/S, WHILE SET (DOCS/NASSP.MD 2). A HOLDS THE BITS TO KEEP, EVERY BIT BUT BGIM'S 07400
# AND THE NEW ONES, AND L THE NEW BITS: THE OTHER BITS OF CHANNEL 12 STAY, AS LUMINARY'S
# WRCHN12 KEEPS THEM (TRIM_GIMBAL_CONTROL_SYSTEM.AGC). THE CALLER BUILDS THE MASK SO THE
# ROUTINE NEEDS NO CONSTANT: SIX WORDS OF BANK 03, WHICH THE JOB AND TASK TABLES SHARE.
# WAND AND WOR ARE ONE INSTRUCTION EACH, SO NO INHINT: AN INTERRUPT BETWEEN THEM SEES THE OLD
# DRIVE OFF AND THE NEW NOT YET ON. GOJAM CLEARS CHANNEL 12, STOPPING THE DRIVE, AND
# NOTHING WRITES THE BITS AGAIN BUT THE PROGRAM.

SETTRIM		EXTEND
		WAND	CHAN12
		LXCH	A		# THE NEW BITS.
		EXTEND
		WOR	CHAN12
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

# THE LANDING RADAR: A REQUEST, THE ANTENNA'S POSITION NOW, AND ITS MOVE. FIXED-FIXED HOLDS
# ONLY THE ENTRIES, FOR THE TABLES' SAKE: A REQUEST AND A MOVE RUN IN BANK 01, BY BANKCALL,
# WHICH KEEPS A AND L AND USES BUF2: SO ONLY A JOB CALLS THEM, UNDER INHINT. THE CALLER'S
# RETURN WAITS IN L.

LRREQ		LXCH	Q
		TC	BANKCALL
		CADR	LRREQ1
		LXCH	Q
		TC	Q

LRMOVE		LXCH	Q
		TC	BANKCALL
		CADR	LRMOVE1
		LXCH	Q
		TC	Q

LRANT		EXTEND			# CHANNEL 33 AS IT IS NOW: $LR JUDGES BITS 6 AND 7.
		READ	CHAN33
		TC	Q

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

# ENTERED FROM THE RADARUPT LEAD-IN, AS MARKRUPT IS. A REQUEST MADE SINCE THE HARDWARE RAISED IT
# (CHANNEL 13 BIT 4 SET AGAIN) MAKES THIS READING ITS PREDECESSOR'S: IT IS DROPPED. IT ONLY KEEPS
# THE READING: $LR JUDGES IT, IN THE JOB.

RADAREAD	TS	BANKRUPT
		CAF	BIT4
		EXTEND
		RAND	CHAN13
		EXTEND
		BZF	+2
		TCF	NOQRSM
		CA	RNRAD
		TS	LRCOUNT
		CAF	SEVEN
		EXTEND
		RAND	CHAN13
		TS	LRSEL
		EXTEND
		DCA	TIME2
		DXCH	LRTIME
		CA	CDUX
		TS	LRCDUX
		CA	CDUY
		TS	LRCDUY
		CA	CDUZ
		TS	LRCDUZ
		EXTEND
		READ	CHAN33
		TS	LR33
		CAF	ONE		# LAST: THE READING IS WHOLE.
		TS	LRSTAT
		TCF	NOQRSM

# LRREQ AND LRMOVE'S BODIES, BY BANKCALL: L HOLDS THE CALLER'S RETURN, SO LRREQ1 KEEPS THE
# SELECT IN Q AND RETURNS BY TCF SWRETURN, AS TC Q WOULD HAVE.

LRREQ1		XCH	Q		# THE SELECT AND ACTIVITY BITS.
		CAF	BIT4
		EXTEND
		RAND	CHAN13
		EXTEND
		BZF	LRASK
		CAF	ZERO		# A READING IN FLIGHT: REFUSED.
		TCF	SWRETURN
LRASK		TS	LRSTAT		# NO READING UNTIL RADAREAD'S.
		EXTEND
		READ	CHAN33
		TS	LRREQ33
		CS	LOW4		# BITS 1-4 OFF, THE OTHERS KEPT,
		EXTEND
		WAND	CHAN13
		CA	Q		# THEN THE BEAM'S.
		EXTEND
		WOR	CHAN13
		TCF	SWRETURN	# NONZERO: ASKED.

LRMOVE1		TS	LRPOSJ		# JOURNAL FIRST: EVERY RESTART WRITES IT AGAIN.
		CS	BIT13
		EXTEND
		WAND	CHAN12
		CA	LRPOSJ
		EXTEND
		WOR	CHAN12
		TC	Q

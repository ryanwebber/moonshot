# Copyright:	Public domain.
# Filename:	save.agc
# Purpose:	Adaptation 2: save-pending words, so a GOJAM in the middle of a
#		save restarts the group in the new state, not with a fresh start.
#
#		A Moonshot save (semantics.md 6.1) copies the arguments of a goto
#		into the new state's parameters and changes phase. GOJAM ignores INHINT, so
#		it can land in the middle. Luminary's PHASCHNG writes PHASE and
#		-PHASE separately, and a GOJAM between the two is alarm 1107 and a
#		fresh start, which loses every group.
#
#		The program emits each save as a routine of its own: the copy,
#		then PHSCHNGX, then TCF SWRETURN. It is entered through SWCALL with
#		interrupts inhibited, and must be idempotent, which a copy and a
#		phase change are. The job runs it through SAVE, which keeps its
#		CADR in the group's save-pending word while it runs. At a restart,
#		REDOSAVS runs every routine whose word is set before anything else
#		looks at the phase tables, so the group restarts in the new state
#		whole. A routine runs with the EBANK its caller had (the job's, or
#		E3 in the restart path) and may change it: SAVE and REDOSAVS put it
#		back. It must lie in banks 0-37, which a CADR reaches
#		without a superbank, and can't start at 37,3777, whose CADR is -0.
#
#		A task saves the same way, in its interrupt. It may have
#		interrupted a job in the middle of a BANKCALL, whose return is in
#		BUF2, which SWCALL uses too, so SAVE keeps BUF2 across the routine
#		(SAVBUF). A Luminary task calls through IBNKCALL, which uses
#		RUPTREG3-4 instead, but a save routine ends at SWRETURN.
#
#		CALLING SEQUENCE
#			INHINT			(STAGING IS COMPLETE)
#			CAF	CADR		(OF THE SAVE ROUTINE)
#			TC	SAVE
#			DEC	G		(THE JOB'S RESTART GROUP, 1-6)
#			RELINT			(RETURNS HERE, STILL INHIBITED)

		BLOCK	02
		SETLOC	FFTAG4
		BANK

		COUNT*	$$/SAVE

SAVE		XCH	Q		# CADR TO Q, RETURN ADDRESS TO A.
		TS	SAVRET
		INDEX	A
		CA	0
		TS	SAVGRP		# G.
		INCR	SAVRET		# RETURN PAST THE G.
		CA	EBANK
		TS	SAVEB
		CA	Q
		INDEX	SAVGRP
		TS	SAVE1 -1	# THE SAVE IS PENDING, IN ONE TS.
		EXTEND			# A TASK'S SAVE CAN INTERRUPT A JOB IN THE
		DCA	BUF2		# MIDDLE OF A BANKCALL, WHOSE RETURN IS IN BUF2,
		DXCH	SAVBUF		# WHICH SWCALL USES: KEEP IT.
		CA	Q
		TC	SWCALL		# RUN IT.
		EXTEND
		DCA	SAVBUF
		DXCH	BUF2
		CA	SAVEB
		TS	EBANK
		CAF	ZERO
		INDEX	SAVGRP
		TS	SAVE1 -1	# DONE: NO LONGER PENDING.
		INDEX	SAVGRP
		TS	RSTCNT1 -1	# A SAVE IS PROGRESS (ESCALATE.AGC).
		TC	SAVRET

# REDOSAVS IS CALLED BY THE RESTART PATH, UNDER INHINT, BEFORE IT CHECKS THE PHASE TABLES. IT RUNS
# THE SAVE ROUTINE OF EVERY GROUP WHOSE SAVE-PENDING WORD IS SET, THEN CLEARS THE WORD.

REDOSAVS	CA	Q
		TS	SAVRET
		CAF	NUMGRPS
REDOLOOP	TS	SAVGRP		# 5 DOWN TO 0, FOR GROUPS 6 DOWN TO 1.
		INDEX	A
		CA	SAVE1
		EXTEND
		BZF	REDONEXT	# NONE PENDING.
		TC	SWCALL		# REDO THE SAVE.
		CAF	STARTEB		# THE RESTART PATH RUNS IN E3.
		TS	EBANK
		CAF	ZERO
		INDEX	SAVGRP
		TS	SAVE1
REDONEXT	CCS	SAVGRP
		TCF	REDOLOOP
		TC	SAVRET

# CLRSAVS IS CALLED AT A FRESH START, WHICH FORGETS EVERY GROUP: EVERY PENDING SAVE, AND THE
# RESTART COUNTS.

CLRSAVS		CAF	ZERO
		TS	SAVE1
		TS	SAVE1 +1
		TS	SAVE1 +2
		TS	SAVE1 +3
		TS	SAVE1 +4
		TS	SAVE1 +5
		TS	RSTCNT1
		TS	RSTCNT1 +1
		TS	RSTCNT1 +2
		TS	RSTCNT1 +3
		TS	RSTCNT1 +4
		TS	RSTCNT1 +5
		TC	Q

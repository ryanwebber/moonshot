# Copyright:	Public domain.
# Filename:	save.agc
# Purpose:	Saves under the scheduler (the jobs proposal 3.3): adapted/save.agc
#		with a save-pending word per job, JSAVE +N for job row N, and one
#		for the interrupt context, JSAVE +0, which every task's end save
#		shares, as interrupts don't nest.
#
#		The save routine is the program's: straight-line, entered through
#		SWCALL under INHINT, ending at SWRETURN. It tests a word it
#		writes only after an unconditional write of it, never before
#		one, so REDOSAVS can run it again from the top after a GOJAM
#		and get the same answer. It may call JOBSTART, JOBSTOP, JOBWAKE
#		(sched.agc), TASKARM, TASKAGN and TASKDSRM (timers.agc). A job's save that
#		completes zeroes its restart count: it is progress. A save REDOSAVS
#		finishes doesn't.
#
#		CALLING SEQUENCES
#			INHINT			A JOB'S, ROW N (STAGING DONE):
#			TC	OWNWORD		0 ENDS IT, JSNEW SENDS IT TO START
#			DEC	N
#			CAF	CADR		(OF THE SAVE ROUTINE)
#			TC	SAVE
#			DEC	N
#			TC	OWNWORD		AGAIN: DID ITS OWN SAVE STOP IT?
#			DEC	N
#			RELINT
#
#			CAF	CADR		A TASK'S END SAVE, IN T3RUPT,
#			TC	SAVE		THEN TCF TASKOVER.
#			DEC	0
#
#		A routine runs with the EBANK its caller had and may change it:
#		SAVE puts it back, and REDOSAVS redoes it in SAVEB's, which SAVE
#		sets before it makes the save pending. It must lie in banks 0-37
#		and not start at 37,3777, as adapted/save.agc says.

		BLOCK	03
		SETLOC	FFTAG6
		BANK

		COUNT*	$$/SAVE

SAVE		XCH	Q		# CADR TO Q, RETURN ADDRESS TO A.
		TS	SAVRET
		INDEX	A
		CA	0
		TS	SAVGRP		# N.
		INCR	SAVRET		# RETURN PAST THE N.
		CAF	SCHBANK		# THE REST IN BANK 01 (SAVE1). SCHBEST KEEPS THE
		XCH	FBANK		# CALLER'S FBANK: ONLY RESUMEAT USES IT, AND IT
		TS	SCHBEST		# DOESN'T RUN IN A SAVE.
		TCF	SAVE1

SAVEBACK	CA	SCHBEST
		TS	FBANK
		TC	SAVRET

		BANK	01

		COUNT*	$$/SAVE

SAVE1		CA	EBANK
		TS	SAVEB
		CA	Q
		INDEX	SAVGRP
		TS	JSAVE		# THE SAVE IS PENDING, IN ONE TS.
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
		TS	JSAVE		# DONE: NO LONGER PENDING.
		CCS	SAVGRP
		TCF	SAVECNT
		TCF	SAVEBACK	# A TASK'S: NO COUNT.
SAVECNT		CAF	ZERO
		INDEX	SAVGRP
		TS	JCOUNT	-1	# A JOB'S SAVE IS PROGRESS.
		TCF	SAVEBACK

		BANK	04		# WITH THE RESTART PATH, ITS ONE CALLER (RESTART.AGC).
		SETLOC	T4RUP
		BANK

		COUNT*	$$/RSTRT

# REDOSAVS, IN THE RESTART PATH: FINISH THE PENDING SAVE. EVERY SAVE RUNS UNDER INHINT, SO AT
# MOST ONE IS EVER PENDING; MORE IS CORRUPTION, AND A FRESH START (RESTART.AGC).

REDOSAVS	CA	Q
		TS	SAVRET
		CAF	ZERO
		TS	SCHCNT
		CAF	SCHNJOBS
REDOCNT		TS	SAVGRP		# NJOBS DOWN TO 0.
		INDEX	A
		CA	JSAVE
		EXTEND
		BZF	+2
		INCR	SCHCNT
		CCS	SAVGRP
		TCF	REDOCNT
		CA	SCHCNT
		AD	NEGONE
		EXTEND
		BZMF	+2
		TCF	RSTBAD		# TWO OR MORE.

		CAF	SCHNJOBS
REDOLOOP	TS	SAVGRP
		INDEX	A
		CA	JSAVE
		EXTEND
		BZF	REDONEXT	# NONE PENDING.
		TS	L
		CA	SAVEB		# IN THE EBANK ITS CALLER HAD, AS SAVE RAN IT: SAVE
		TS	EBANK		# SETS SAVEB BEFORE IT MAKES THE SAVE PENDING.
		CA	L
		TC	SWCALL		# REDO THE SAVE.
		CAF	STARTEB		# THE RESTART PATH RUNS IN E3.
		TS	EBANK
		CAF	ZERO
		INDEX	SAVGRP
		TS	JSAVE
REDONEXT	CCS	SAVGRP
		TCF	REDOLOOP
		TC	SAVRET

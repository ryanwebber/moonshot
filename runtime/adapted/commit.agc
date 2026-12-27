# Copyright:	Public domain.
# Filename:	commit.agc
# Purpose:	Adaptation 2: commit-pending words, so a GOJAM in the middle of a
#		commit restarts the group in the new state, not with a fresh start.
#
#		A Moonshot commit (semantics.md 6.1) copies a job's staged values
#		into its state's values and changes phase. GOJAM ignores INHINT, so
#		it can land in the middle. Luminary's PHASCHNG writes PHASE and
#		-PHASE separately, and a GOJAM between the two is alarm 1107 and a
#		fresh start, which loses every group.
#
#		The program emits each commit as a routine of its own: the copy,
#		then PHSCHNGX, then TCF SWRETURN. It is entered through SWCALL with
#		interrupts inhibited, and must be idempotent, which a copy and a
#		phase change are. The job runs it through COMMIT, which keeps its
#		CADR in the group's commit-pending word while it runs. At a restart,
#		REDOCMTS runs every routine whose word is set before anything else
#		looks at the phase tables, so the group restarts in the new state
#		whole. A routine runs with the EBANK its caller had (the job's, or
#		E3 in the restart path) and may change it: COMMIT and REDOCMTS put it
#		back. It must lie in banks 0-37, which a CADR reaches
#		without a superbank, and can't start at 37,3777, whose CADR is -0.
#
#		A task commits the same way, in its interrupt. It may have
#		interrupted a job in the middle of a BANKCALL, whose return is in
#		BUF2, which SWCALL uses too, so COMMIT keeps BUF2 across the routine
#		(CMTBUF). A Luminary task calls through IBNKCALL, which uses
#		RUPTREG3-4 instead, but a commit routine ends at SWRETURN.
#
#		CALLING SEQUENCE
#			INHINT			(STAGING IS COMPLETE)
#			CAF	CADR		(OF THE COMMIT ROUTINE)
#			TC	COMMIT
#			DEC	G		(THE JOB'S RESTART GROUP, 1-6)
#			RELINT			(RETURNS HERE, STILL INHIBITED)

		BLOCK	02
		SETLOC	FFTAG4
		BANK

		COUNT*	$$/COMMIT

COMMIT		XCH	Q		# CADR TO Q, RETURN ADDRESS TO A.
		TS	CMTRET
		INDEX	A
		CA	0
		TS	CMTGRP		# G.
		INCR	CMTRET		# RETURN PAST THE G.
		CA	EBANK
		TS	CMTEB
		CA	Q
		INDEX	CMTGRP
		TS	COMMIT1 -1	# THE COMMIT IS PENDING, IN ONE TS.
		EXTEND			# A TASK'S COMMIT CAN INTERRUPT A JOB IN THE
		DCA	BUF2		# MIDDLE OF A BANKCALL, WHOSE RETURN IS IN BUF2,
		DXCH	CMTBUF		# WHICH SWCALL USES: KEEP IT.
		CA	Q
		TC	SWCALL		# RUN IT.
		EXTEND
		DCA	CMTBUF
		DXCH	BUF2
		CA	CMTEB
		TS	EBANK
		CAF	ZERO
		INDEX	CMTGRP
		TS	COMMIT1 -1	# DONE: NO LONGER PENDING.
		INDEX	CMTGRP
		TS	RSTCNT1 -1	# A COMMIT IS PROGRESS (ESCALATE.AGC).
		TC	CMTRET

# REDOCMTS IS CALLED BY THE RESTART PATH, UNDER INHINT, BEFORE IT CHECKS THE PHASE TABLES. IT RUNS
# THE COMMIT ROUTINE OF EVERY GROUP WHOSE COMMIT-PENDING WORD IS SET, THEN CLEARS THE WORD.

REDOCMTS	CA	Q
		TS	CMTRET
		CAF	NUMGRPS
REDOLOOP	TS	CMTGRP		# 5 DOWN TO 0, FOR GROUPS 6 DOWN TO 1.
		INDEX	A
		CA	COMMIT1
		EXTEND
		BZF	REDONEXT	# NONE PENDING.
		TC	SWCALL		# REDO THE COMMIT.
		CAF	STARTEB		# THE RESTART PATH RUNS IN E3.
		TS	EBANK
		CAF	ZERO
		INDEX	CMTGRP
		TS	COMMIT1
REDONEXT	CCS	CMTGRP
		TCF	REDOLOOP
		TC	CMTRET

# CLRCMTS IS CALLED AT A FRESH START, WHICH FORGETS EVERY GROUP: EVERY PENDING COMMIT, AND THE
# RESTART COUNTS.

CLRCMTS		CAF	ZERO
		TS	COMMIT1
		TS	COMMIT1 +1
		TS	COMMIT1 +2
		TS	COMMIT1 +3
		TS	COMMIT1 +4
		TS	COMMIT1 +5
		TS	RSTCNT1
		TS	RSTCNT1 +1
		TS	RSTCNT1 +2
		TS	RSTCNT1 +3
		TS	RSTCNT1 +4
		TS	RSTCNT1 +5
		TC	Q

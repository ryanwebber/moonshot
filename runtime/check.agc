# Copyright:	Public domain.
# Filename:	check.agc
# Purpose:	CHKFAIL, where compiled code goes when a runtime check fails (an
#		array index out of range, say). It does what the running root's
#		on_error says, its word of the program's JOBPOL table, one a job
#		row, or of its TASKPOL table, one a task row (docs/runtime.md
#		section 7):
#		0	Abort: abort the program, as a goto abort does (abort.agc),
#			which records the code exactly once;
#		1	Continue: record the check's code in FAILREG as ALARM does
#			(the first code in FAILREG, the second in FAILREG +1, the
#			most recent in FAILREG +2, with bit 15 set there once there
#			have been more than three), turn on the PROG light, release
#			interrupts, and return past the code;
#		2	Restart: record the code as ALARM does, then restart as a
#			GOJAM does (RSTCHK, sched/restart.agc): the restart counts
#			against the root, so a check that fails every time escalates
#			to an abort with 1110, and every job runs again from its
#			resume word. Never a task's: a task's on_error can't say it.
#		With no root running (RUNROOT +0, PROGINIT), a failed check aborts.
#
#		FAILREG is empty after power-up, which records no alarm here. A
#		fresh start after a restart keeps it, as Luminary does, so that it
#		still says why.
#
#		CALLING SEQUENCE
#			TC	CHKFAIL
#			OCT	CODE
#			...			(RETURNS HERE, UNDER CONTINUE)

		BLOCK	02
		SETLOC	FFTAG4
		BANK

		EBANK=	FAILREG

		COUNT*	$$/CHECK

CHKFAIL		CCS	RUNROOT		# JOB ROW N GIVES N - 1, ITS WORD OF JOBPOL,
		TCF	CHKJOB		# AND TASK -M GIVES M - 1, ITS WORD OF TASKPOL.
		TCF	CHKABORT	# +0: NO ROOT.
		TCF	CHKTASK
		TCF	CHKABORT
CHKJOB		INDEX	A
		CA	JOBPOL
		INDEX	A
		TCF	CHKDISP
CHKTASK		INDEX	A
		CA	TASKPOL
		INDEX	A
		TCF	CHKDISP

CHKDISP		TCF	CHKABORT	# 0, ABORT.
		TCF	ALARM		# 1, GO ON: ALARM RECORDS IT AND RETURNS PAST THE CODE.

		INHINT			# 2, RESTART: RECORD THE CODE AS BAILOUT DOES,
		CA	Q
		TS	ALMCADR
		INDEX	Q
		CA	0
		TS	L
		TC	PRIOENT		# WHICH RETURNS PAST ONE WORD,
		NOOP
					# PRIOENT'S EXIT RELEASES INTERRUPTS, SO A TASK
					# MAY RUN HERE BEFORE RSTCHK INHIBITS THEM AGAIN,
					# AS AFTER LUMINARY'S BAILOUT. TASKOVER PUTS
					# RUNROOT BACK FROM CURJOB, SO THE RESTART STILL
					# COUNTS AGAINST THIS JOB.
		TC	POSTJUMP	# AND RESTART, COUNTED AGAINST THE ROOT.
		CADR	RSTCHK

CHKABORT	INHINT			# ABORT THE PROGRAM, WITH THE CODE.
		INDEX	Q
		CA	0
		TC	ABTSTGA
		TCF	ABTGO

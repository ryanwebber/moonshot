# Copyright:	Public domain.
# Filename:	select.agc
# Purpose:	SELECTP, the select of a program (the jobs proposal 1.4, 4.4): what
#		a save routine's select applies, and the abort path's. It reads the
#		program's tables (docs/runtime.md, the scheduler), a word a program
#		row from P00's, 0:
#
#			PROGNUM		ITS NUMBER, WHAT PROG SHOWS (MODREG)
#			PROGBIT		ITS BIT OF THE MEMBERSHIP MASKS, 0 FOR P00
#			PROGABT		THE ROW AN ABORT WHILE IT'S SELECTED SELECTS,
#					+ 1, OR +0 FOR AN ABORT PROGRAM (ABORT.AGC)
#
#		and a membership mask a job row, JOBPRGS, and a task row, TASKPRGS:
#		the bits of the programs that list it, +0 for one in no program;
#		and TASKPER, a task row's: nonzero for a periodic task.
#
#		SELECTP writes the row into SELPROG and its number into MODREG,
#		then walks the jobs and the tasks. A job or task in no program goes
#		on as it is. One the new program doesn't list is stopped (ENDROW) or
#		disarmed (TASKDSRA). One it lists is started (JOBSTRTA) unless it
#		runs already, or, if periodic, armed at now (TASKNOW) unless it's
#		armed already; a one-shot task waits for an arm.
#
#		It is repeatable, so a save routine or the abort path may call it
#		and be redone: it writes SELPROG before anything tests it, and each
#		row's request leaves what a second one would (sched.agc, JOBSTART).
#		SELRET is nonzero while a select is under way, from before SELPROG
#		is written until the walk ends: when the abort path drops a save
#		that a GOJAM caught in its select, it calls SELECTP on SELPROG to
#		finish the walk (restart.agc, ABTFIN), so that no row outside the
#		selected program runs.
#
#		CALLING SEQUENCE (UNDER INHINT)
#			CA	ROW
#			TC	SELECTP
#			...			(RETURNS HERE)
#
#		The walk is in bank 04, with the timer list; SELECTP and SELBACK,
#		in fixed-fixed, switch FBANK to it and back.

		BLOCK	03
		SETLOC	FFTAG6
		BANK

		COUNT*	$$/SELECT

SELECTP		TS	SELCNT
		CA	Q		# SELRET IS NONZERO FROM BEFORE SELPROG IS WRITTEN
		TS	SELRET		# UNTIL THE WALK IS DONE: A SELECT UNDER WAY,
		CA	FBANK		# WHICH ABTFIN FINISHES IF IT DROPS ITS SAVE.
		TS	SELFB
		CAF	TMRBANK
		TS	FBANK
		TCF	SELECTP1

SELBACK		CA	SELFB		# DONE: RETURN, CLEARING SELRET.
		TS	FBANK
		CAF	ZERO
		XCH	SELRET
		TS	Q
		TC	Q

		BANK	04
		SETLOC	T4RUP
		BANK

		COUNT*	$$/SELECT

SELECTP1	CA	SELCNT
		TS	SELPROG
		INDEX	SELPROG
		CA	PROGNUM
		TS	MODREG

		CAF	SCHNJOBS	# THE JOBS, NJOBS DOWN TO 1.
SELJTOP		CCS	A
		TCF	SELJROW
		TCF	SELTASKS
SELJROW		TS	SELCNT		# THE ROW - 1.
		INDEX	A
		CA	JOBPRGS
		EXTEND
		BZF	SELJNEXT	# IN NO PROGRAM: IT GOES ON.
		INDEX	SELPROG
		MASK	PROGBIT
		EXTEND
		BZF	SELJSTOP
		CA	SELCNT		# LISTED: STARTED, UNLESS IT RUNS ALREADY.
		AD	ONE
		TC	JOBSTRTA
		TCF	SELJNEXT
SELJSTOP	CA	SELCNT		# NOT LISTED: STOPPED.
		AD	ONE
		TC	ENDROW
SELJNEXT	CA	SELCNT
		TCF	SELJTOP

SELTASKS	CAF	SCHNTSKS	# THE TASKS, NTASKS DOWN TO 1.
SELTTOP		CCS	A
		TCF	SELTROW
		TCF	SELBACK
SELTROW		TS	SELCNT		# THE ROW - 1.
		INDEX	A
		CA	TASKPRGS
		EXTEND
		BZF	SELTNEXT	# IN NO PROGRAM: IT GOES ON.
		INDEX	SELPROG
		MASK	PROGBIT
		EXTEND
		BZF	SELTSTOP
		INDEX	SELCNT		# LISTED: A PERIODIC TASK IS ARMED AT NOW,
		CA	TASKPER		# UNLESS IT IS ALREADY.
		EXTEND
		BZF	SELTNEXT
		CA	SELCNT
		AD	ONE
		TC	TASKNOW
		TCF	SELTNEXT
SELTSTOP	CA	SELCNT		# NOT LISTED: DISARMED.
		AD	ONE
		TC	TASKDSRA
SELTNEXT	CA	SELCNT
		TCF	SELTTOP

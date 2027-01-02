# Copyright:	Public domain.
# Filename:	t5disp.agc
# Purpose:	T5RUPT dispatch to the program's T5 tasks (semantics.md 8.2; the
#		jobs proposal 2.2 and 10).
#		In Luminary the DAP owns T5RUPT: each DAP routine sets T5ADR and
#		TIME5 for the next, and a restart puts T5ADR back to DAPIDLER, which
#		Luminary's DAP start-up then took over. Here T5ADR always holds
#		T5DISP: every restart sets it (RSTHW, sched/restart.agc), where
#		Luminary set DAPIDLER, and the TIME5 it sets brings the first T5RUPT
#		within 30 to 40 ms.
#
#		The program's T5 tasks, `task X(every: p, timer: Timer::T5)`, each
#		have a row of the task table and a timer entry as any task has
#		(sched/timers.agc): the last rows, from T5ROW (NTASKS + 1 for none).
#		They share one `every`, and T5RUPT runs them in turn, one a run, as
#		Luminary's DAP runs PAXIS and then QRAXIS: a round of T5LAST + 1
#		slots (T5LAST -1 for none), slot T5LAST first, the task at T5ROW.
#		Slot K runs row T5ROW + T5LAST - K and sets TIME5 to T5SET +K, the
#		wait to the next slot's run (40000 minus the centiseconds), so the
#		round takes the `every` and each task runs once in it; with none,
#		T5SET is 100 ms. T5SLOT keeps the last run's slot; a restart
#		leaves it, so the round goes on where it was. Each entry's armed
#		word says whether its task runs: TASKARM and TASKDSRM arm and disarm
#		it as any task's, a select sets it at once (T5SEL), a restart keeps
#		it, and TMRLINK never puts it on T3's list. Each T5RUPT, T5DISP sets
#		TIME5 for the next slot and runs that slot's task if it's armed, as
#		T3RUPT runs a task (T3TASK): with the running-root word -M, in the
#		BBANK and superbank of its 2CADR. No select leaves a T5 row to step,
#		so T5DISP has no catch-up to make.
#		T5DISP doesn't run it in the restart window (RSTWIN): T3SEEN is +0
#		there, and the restart hasn't yet counted or redone the root a GOJAM
#		cut.
#
#		The task ends with TCF T5OVER after its end save, which keeps it
#		armed; or, as a T3 task, with TCF TASKEND or through the abort path
#		(TASKOVER), which find it disarmed and end T3RUPT's way.

		BLOCK	02
		SETLOC	FFTAG4
		BANK

		COUNT*	$$/T5

		EBANK=	LST1
T5DSPADR	2CADR	T5DISP

# SELT5, FROM THE SELECT IN BANK 04 (SELECT.AGC, SELTALL), UNDER INHINT: T5SEL IN BANK 01, THEN
# BACK TO BANK 04 AT THE CALLER'S Q, KEPT IN SELR.

SELT5		CA	Q
		TS	SELR
		CAF	T5SELBNK
		TS	FBANK
		TCF	T5SEL
SELT5BK		CAF	TMRBANK
		TS	FBANK
		TC	SELR
T5SELBNK	CADR	T5SEL

# T5OVER: THE T5 TASK'S RUN ENDS, ITS END SAVE DONE, FROM THE TASK'S BANK: ON TO T5END IN BANK 01.
# IN BANK 03'S FIXED-FIXED, AS BANK 02'S IS FULL, AND NO MORE OF IT THAN THE JUMP: EACH WORD
# THERE IS ONE THE TASK TABLES DON'T HAVE (BANKS.RS, TABLE_ROOM).

		BLOCK	03
		SETLOC	FFTAG6
		BANK

		COUNT*	$$/T5

T5OVER		CAF	T5DSPADR
		TS	FBANK
		TCF	T5END

# ENTERED FROM THE T5RUPT LEAD-IN, WITH THE INTERRUPTED BBANK IN L, IN BANK 01: THE LEAD-IN
# GOES BY T5ADR'S 2CADR, AND FIXED-FIXED IS FULL.

		BANK	01
		EBANK=	LST1
		COUNT*	$$/T5

T5DISP		LXCH	BANKRUPT
		EXTEND
		QXCH	QRUPT
		CAF	T5LAST		# THE ROUND'S SLOTS LESS ONE, -1 WITH NO T5 TASK.
		EXTEND
		BZMF	T5FEW
		CCS	T5SLOT		# SEVERAL: THIS RUN'S SLOT IS THE ONE BELOW THE LAST RUN'S,
		TCF	T5KEEP		# OR THE ROUND'S TOP AFTER SLOT 0.
		TCF	T5TOP
		TCF	T5TOP
T5TOP		CAF	T5LAST
T5KEEP		TS	T5SLOT
T5SLOTK		TS	L		# SLOT K: TIME5 FOR THE NEXT ONE.
		INDEX	A
		CAF	T5SET
		TS	TIME5
		CA	T3SEEN
		EXTEND
		BZF	RESUME		# THE RESTART WINDOW.
		CS	L		# ITS ROW M, T5ROW + T5LAST - K, AND 3 M FOR THE TASK
		AD	T5LAST		# TABLE (TIMERS.AGC, TASKOF), INLINE.
		AD	T5ROW
		TS	SCHIDX
		DOUBLE
		AD	SCHIDX
		TS	SCHIDX
		INDEX	A
		CAF	TASKTAB	-1	# ITS ENTRY.
		TS	T3ENTRY
		INDEX	A
		CA	2		# ITS ARMED WORD, -M, IS THE RUNNING-ROOT WORD, AS
		EXTEND			# T3TASK SETS IT; +0, DISARMED: NOTHING TO RUN.
		BZF	RESUME
		TS	RUNROOT
		CA	BANKRUPT	# THE INTERRUPTED SUPERBANK WITH ITS BBANK, AS
		EXTEND			# T3RUPT KEEPS IT.
		ROR	SUPERBNK
		TS	BANKRUPT
		EXTEND			# THE TASK, IN THE BANKS OF ITS 2CADR.
		INDEX	SCHIDX
		DCA	TASKTAB	-3
		XCH	L
		EXTEND
		WRITE	SUPERBNK
		XCH	L
		DTCB

# T5END: A RUN THAT ENDS IS PROGRESS: ITS RESTART COUNT, THEN THE JOB IT INTERRUPTED, OR +0,
# RUNS AGAIN.

T5END		CAF	ZERO
		INDEX	T3ENTRY
		TS	4
		CA	CURJOB
		TS	RUNROOT
		CA	BANKRUPT
		EXTEND
		WRITE	SUPERBNK
		TCF	RESUME

# T5SEL: THE STEP OF EACH T5 TASK'S ROW, FOR THE SELECT (SELECT.AGC, SELTALL), AT ONCE: SELALL
# LEAVES THEM OUT, SO NO T5 ROW IS EVER PENDING AND T5RUPT RUNS ITS TASK WITH NO CATCH-UP. A T5
# TASK IS PERIODIC AND NEVER ON T3'S LIST, AND ITS DUE TIME UNUSED, SO ITS STEP IS ITS ARMED WORD
# ALONE: -M IF SELPROG LISTS IT, AS A STOP THEN AN ARM AT NOW LEAVES IT, OR +0 IF NOT; A ROW IN NO
# PROGRAM IS LEFT AS IT IS. REPEATABLE, BY SELPROG. ROWS T5ROW + K, K FROM T5LAST DOWN TO 0.

T5SEL		CAF	T5LAST
		AD	TWO		# C + 1, C THE T5 TASKS: T5LAST + 1 WOULD GIVE -0
		CCS	A		# WITH NONE. C, ALWAYS.
T5SLOOP		CCS	A		# K = C - 1.
		TCF	+2
		TCF	SELT5BK		# NONE LEFT.
		TS	SELW		# K.
		AD	T5ROW
		TS	SELA		# M.
		INDEX	A
		CAF	TASKPRGS -1	# THE PROGRAMS THAT LIST IT.
		EXTEND
		BZF	T5SNEXT		# NONE: LEFT.
		INDEX	SELPROG
		MASK	PROGBIT
		EXTEND
		BZF	+2		# NOT SELPROG: +0.
		CS	SELA		# SELPROG: -M.
		TS	SELB
		CA	SELA
		TC	TASKOF
		XCH	SELB		# THE ENTRY IN SELB, ITS ARMED WORD IN A.
		INDEX	SELB
		TS	2
T5SNEXT		CA	SELW
		TCF	T5SLOOP

T5FEW		EXTEND
		BZF	T5SLOTK		# ONE: SLOT 0.
		CAF	T5SET		# NONE: 100 MS ON.
		TS	TIME5
		TCF	RESUME

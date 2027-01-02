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
#		word says whether its task runs: a select, TASKARM and TASKDSRM arm
#		and disarm it as any task's, a restart keeps it, and TMRLINK never
#		puts it on T3's list. Each T5RUPT, T5DISP sets TIME5 for the next
#		slot and runs that slot's task if it's armed, as T3RUPT runs a task
#		(T3TASK): with the running-root word -M, in the BBANK and superbank
#		of its 2CADR, after its row's step if a select left one pending.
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

# T5RUN, FROM T5DISP, UNDER INHINT, THE SUPERBANK IN BANKRUPT AND THE SLOT'S ROW IN T3ENTRY: THE
# TASK'S ROW STEPPED, THEN THE TASK RUN IF IT'S STILL ARMED (A = M - 1 FOR T3TASK), OR THE
# INTERRUPT ENDED.

T5RUN		CAF	TMRBANK
		TS	FBANK
		CA	T3ENTRY
		TC	STCATCH
		CA	T3ENTRY
		TC	TASKOF
		TS	T3ENTRY
		INDEX	A
		CCS	2
		TCF	T5DONE
		TCF	T5DONE		# DISARMED.
		TCF	T3TASK
		TCF	T5DONE

# IN BANK 03'S FIXED-FIXED, AS BANK 02'S IS FULL.

		BLOCK	03
		SETLOC	FFTAG6
		BANK

		COUNT*	$$/T5

# T5OVER: THE T5 TASK'S RUN ENDS, ITS END SAVE DONE. A RUN THAT ENDS IS PROGRESS: ITS RESTART
# COUNT, THEN THE JOB IT INTERRUPTED, OR +0, RUNS AGAIN.

T5OVER		CAF	ZERO
		INDEX	T3ENTRY
		TS	4
		CA	CURJOB
		TS	RUNROOT
T5DONE		CA	BANKRUPT
		EXTEND
		WRITE	SUPERBNK
		TCF	RESUME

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
		CS	L		# ITS ROW, T5ROW + T5LAST - K, ACROSS T5RUN.
		AD	T5LAST
		AD	T5ROW
		TS	T3ENTRY
		CA	BANKRUPT	# THE INTERRUPTED SUPERBANK WITH ITS BBANK, AS
		EXTEND			# T3RUPT KEEPS IT.
		ROR	SUPERBNK
		TS	BANKRUPT
		TCF	T5RUN

T5FEW		EXTEND
		BZF	T5SLOTK		# ONE: SLOT 0.
		CAF	T5SET		# NONE: 100 MS ON.
		TS	TIME5
		TCF	RESUME

# Copyright:	Public domain.
# Filename:	t5disp.agc
# Purpose:	T5RUPT dispatch to a program task (semantics.md 8.2).
#		In Luminary the DAP owns T5RUPT: each DAP routine sets T5ADR and
#		TIME5 for the next, and a restart puts T5ADR back to DAPIDLER, which
#		Luminary's DAP start-up then took over. The runtime has no DAP, so
#		without this a restart ends the program's T5RUPT task for good.
#
#		The runtime keeps the program's task as a 2CADR in T5PROG (+0 for
#		none) and its period as a TIME5 setting in T5TIME, in unswitched
#		erasable that a restart leaves alone. T5ADR always holds T5DISP:
#		every restart sets it (RSTHW, sched/restart.agc), where Luminary set
#		DAPIDLER, and the TIME5 it sets brings the first T5RUPT within 30 ms.
#		Each T5RUPT, T5DISP sets TIME5 for the next period and calls the
#		task, or with no task waits 100 ms as DAPIDLER did. A fresh start
#		forgets the task (T5CLEAR).
#
#		The task runs in interrupt context, entered with the BBANK of its
#		2CADR, and ends with TCF RESUME.
#
#		CALLING SEQUENCES (UNDER INHINT)
#			CAF	TIME5SET	(40000 - PERIOD IN CENTISECONDS)
#			TC	T5START
#			2CADR	TASK
#			...			(RETURNS HERE)
#
#			TC	T5STOP

		BLOCK	02
		SETLOC	FFTAG4
		BANK

		COUNT*	$$/T5

T5START		TS	T5TIME
		TS	TIME5		# THE FIRST RUN, ONE PERIOD FROM NOW.
		EXTEND
		INDEX	Q
		DCA	0
		DXCH	T5PROG		# ONE INSTRUCTION, SO NEVER HALF WRITTEN.
		EXTEND
		DCA	T5DSPADR
		DXCH	T5ADR
		CAF	TWO
		ADS	Q
		TC	Q

T5STOP		CAF	ZERO
		TS	T5PROG
		TC	Q

T5CLEAR		EQUALS	T5STOP		# AT A FRESH START.

		EBANK=	LST1
T5DSPADR	2CADR	T5DISP

# ENTERED FROM THE T5RUPT LEAD-IN, WITH THE INTERRUPTED BBANK IN L.

T5DISP		LXCH	BANKRUPT
		EXTEND
		QXCH	QRUPT
		CA	T5PROG
		EXTEND
		BZF	T5IDLE
		CA	T5TIME
		TS	TIME5
		EXTEND
		DCA	T5PROG
		DTCB

T5IDLE		CAF	MS100
		TS	TIME5
		TCF	RESUME

# Copyright:	Public domain.
# Filename:	abort.agc
# Purpose:	An abort that records its alarm code exactly once however the
#		computer restarts (the jobs proposal 4.4): a goto abort
#		(semantics.md 6.6), a failed check under on_error Abort, and the
#		restart path's escalation (sched/restart.agc).
#
#		ALARM appends a code to FAILREG in place, so running it again
#		appends the code again. An abort stages instead: ABTSTAGE works out
#		what FAILREG will hold, with the code appended as ALARM appends it,
#		into ABTREG, and the program the abort selects into ABTSEL: the
#		selected one's abort row + 1, or +0 while an abort program is
#		selected, which keeps the selection. ABTGO then sets the abort
#		path's save-pending word, ABTPND, to the running root and runs the
#		path (ABTFIN): ABTCOMIT copies ABTREG into FAILREG and lights PROG,
#		the root ends, SELECTP selects ABTSEL's program, and ABTPND is
#		cleared. A restart before ABTPND is set runs the state or the
#		check again, which stages the same words from the same FAILREG and
#		the same selection; one after it finishes the path, which copies
#		the same words and selects the same program.
#
#		With no root running (PROGINIT), and for the restart path's
#		fresh-start loop, the abort is of the whole program: ABTALL, which
#		the restart path finishes by ending every job and task and
#		selecting P00 (V37KLEAN).
#
#		CALLING SEQUENCES
#			INHINT
#			TC	ABTSTAGE
#			OCT	CODE
#			...			(RETURNS HERE)
#
#			INHINT
#			CA	CODE
#			TC	ABTSTGA
#			...			(RETURNS HERE)
#
#			TCF	ABTGO		(UNDER INHINT, STAGED: DOESN'T RETURN)
#
#			TC	ABTCOMIT	(FROM THE RESTART PATH)
#			...			(RETURNS HERE)

		BLOCK	02
		SETLOC	FFTAG4
		BANK

		EBANK=	FAILREG

		COUNT*	$$/ABORT

ABTSTAGE	INDEX	Q		# THE CODE AFTER THE CALL,
		CA	0
		INCR	Q		# RETURNING PAST IT.
ABTSTGA		TS	ABTREG +2	# THE CODE IN A: KEEP IT WHILE
		INDEX	SELPROG		# THE PROGRAM IT SELECTS IS STAGED,
		CA	PROGABT
		TS	ABTSEL
		EXTEND
		DCA	FAILREG		# FAILREG AS IT IS
		DXCH	ABTREG
		CA	FAILREG +2
		XCH	ABTREG +2	# IS COPIED,
		TS	L		# AND THEN THE CODE GOES
		CCS	ABTREG		# IN THE FIRST WORD THAT'S CLEAR, AS ALARM DOES.
		TCF	ABTSTG2
		LXCH	ABTREG
		TC	Q

ABTSTG2		CCS	ABTREG +1
		TCF	ABTSTG3
		LXCH	ABTREG +1
		TC	Q

ABTSTG3		CA	ABTREG +2
		MASK	POSMAX
		CCS	A
		TCF	ABTMULT
		LXCH	ABTREG +2
		TC	Q

ABTMULT		CA	L		# MORE THAN THREE: THE LATEST, WITH BIT 15.
		AD	BIT15
		TS	ABTREG +2
		TC	Q

ABTGO		CA	RUNROOT		# THE ROOT IT ENDS: THE PATH IS UNDER WAY, AND A
		EXTEND			# GOJAM FROM HERE ON FINISHES IT.
		BZF	ABTGOALL
		TS	ABTPND
		TC	POSTJUMP
		CADR	ABTRUN

ABTGOALL	CAF	ONE		# NO ROOT: THE WHOLE PROGRAM, WHICH THE RESTART
		TS	ABTALL		# FINISHES.
		TC	POSTJUMP
		CADR	ENEMA

ABTCOMIT	EXTEND
		DCA	ABTREG
		DXCH	FAILREG
		CA	ABTREG +2
		TS	FAILREG +2
		CS	DSPTAB +11D	# PROG ON, AS PROGLARM DOES: AGAIN, IT STAYS ON.
		MASK	OCT40400
		ADS	DSPTAB +11D
		TC	Q

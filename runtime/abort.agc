# Copyright:	Public domain.
# Filename:	abort.agc
# Purpose:	A whole-program abort that records its alarm code exactly once
#		however the computer restarts: a goto abort (semantics.md 6.6), a
#		failed check under on_error Abort, and the restart path's own (the
#		scheduler's, sched/restart.agc).
#
#		ALARM appends a code to FAILREG in place, so running it again
#		appends the code again. An abort stages instead: ABTSTAGE works out
#		what FAILREG will hold, with the code appended as ALARM appends it,
#		into ABTREG. ABTGO then sets ABTALL and restarts through ENEMA; the
#		restart path sees ABTALL, and ABTCOMIT copies ABTREG into FAILREG
#		and lights PROG, before the program's safe state runs and every job
#		and task ends. A restart before ABTALL is set runs the state or the
#		check again, which stages the same words from the same FAILREG; one
#		after it finishes the abort, which copies the same words.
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

ABTGO		CAF	ONE		# THE ABORT IS UNDER WAY: A GOJAM FROM HERE ON
		TS	ABTALL		# FINISHES IT, AND SO DOES THE RESTART.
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

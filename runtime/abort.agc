# Copyright:	Public domain.
# Filename:	abort.agc
# Purpose:	The two halves of a goto abort (semantics.md 6.6), which records
#		its alarm code exactly once however the computer restarts.
#
#		ALARM appends a code to FAILREG in place, so running it again
#		appends the code again. A goto abort is a save instead: ABTSTAGE,
#		from the state's code, works out what FAILREG will hold, with the
#		code appended as ALARM appends it, into ABTREG; then the save's
#		routine calls ABTCOMIT, which copies ABTREG into FAILREG and lights
#		PROG, before it changes to the phase of the abort state. A restart
#		before the save runs the state again, which stages the same words
#		from the same FAILREG. One in the routine runs the routine again,
#		which copies the same words. One after it enters the abort state.
#
#		CALLING SEQUENCES
#			TC	ABTSTAGE	(FROM THE STATE'S CODE)
#			OCT	CODE
#			...			(RETURNS HERE)
#
#			TC	ABTCOMIT	(FROM THE SAVE ROUTINE, UNDER INHINT)
#			...			(RETURNS HERE)

		BLOCK	02
		SETLOC	FFTAG4
		BANK

		EBANK=	FAILREG

		COUNT*	$$/ABORT

ABTSTAGE	EXTEND
		DCA	FAILREG		# FAILREG AS IT IS,
		DXCH	ABTREG
		CA	FAILREG +2
		TS	ABTREG +2
		INDEX	Q		# AND THE CODE, IN L,
		CA	0
		TS	L
		INCR	Q		# RETURNING PAST IT,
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

ABTCOMIT	EXTEND
		DCA	ABTREG
		DXCH	FAILREG
		CA	ABTREG +2
		TS	FAILREG +2
		CS	DSPTAB +11D	# PROG ON, AS PROGLARM DOES: AGAIN, IT STAYS ON.
		MASK	OCT40400
		ADS	DSPTAB +11D
		TC	Q

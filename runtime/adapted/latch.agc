# Copyright:	Public domain.
# Filename:	latch.agc
# Purpose:	Adaptation 5: latched output discretes, re-issued on every
#		restart (semantics.md 13).
#		GOJAM zeroes the output channels. Luminary latches the engine in
#		ENGONFLG and re-issues it, with THRUST DRIVE, in SETINFL, but only
#		on a hardware restart: a software restart (BAILOUT, 1201/1202)
#		goes through ENEMA, which skips SETINFL, and STARTSB2 clears
#		THRUST DRIVE (channel 14 bit 4) on the way. So after a 1202 the
#		throttle counter stopped driving until a job set it again.
#
#		RELATCH is SETINFL's code made a subroutine, and STARTSB2 ends by
#		jumping to it, so every restart path re-issues the latches: GOJAM
#		(DORSTART), ENEMA and GOPROG2 alike. SETINFL is left as a jump.
#		ENGINEON and ENGINOFF set the engine and its latch together.
#
#		CALLING SEQUENCES (UNDER INHINT)
#			TC	ENGINEON
#			TC	ENGINOFF

		BLOCK	02
		SETLOC	FFTAG4
		BANK

		COUNT*	$$/LATCH

ENGINEON	CS	ENGONBIT	# LATCH FIRST, SO A RESTART BETWEEN THE TWO
		MASK	FLAGWRD5	# WRITES TURNS THE ENGINE ON.
		AD	ENGONBIT
		TS	FLAGWRD5
		CS	PRIO30		# BITS 13 AND 14 OFF, THEN ENGINE ON.
		EXTEND
		RAND	DSALMOUT
		AD	BIT13
		EXTEND
		WRITE	DSALMOUT
		TC	Q

ENGINOFF	CS	ENGONBIT
		MASK	FLAGWRD5
		TS	FLAGWRD5
		CS	PRIO30		# BITS 13 AND 14 OFF, THEN ENGINE OFF.
		EXTEND
		RAND	DSALMOUT
		AD	BIT14
		EXTEND
		WRITE	DSALMOUT
		TC	Q

# LUMINARY'S SETINFL, AS A SUBROUTINE.

RELATCH		CA	BIT4		# TURN ON THROTTLE COUNTER
		EXTEND
		WOR	CHAN14		# TURN ON THRUST DRIVE
		CS	FLAGWRD5
		MASK	ENGONBIT
		CCS	A
		TCF	+5
		CAF	BIT13
		EXTEND
		WOR	DSALMOUT	# TURN ENGINE ON
		TC	Q
 +5		CAF	BIT14
		EXTEND
		WOR	DSALMOUT	# TURN ENGINE OFF.
		TC	Q

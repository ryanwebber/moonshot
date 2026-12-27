# Copyright:	Public domain.
# Filename:	phschngx.agc
# Purpose:	Adaptation 1: PHSCHNGX, a PHASCHNG that leaves interrupts as its
#		caller had them. Luminary's PHASCHNG does its own INHINT and always
#		ends with RELINT, so a caller can't make a phase change part of a
#		longer stretch under INHINT. A Moonshot commit has to: it copies the
#		staged values and changes phase under one INHINT (semantics.md 6.1).
#
#		PHSCHNGX takes the same calling sequence as PHASCHNG, in every form
#		(A, B and C), and must be called under INHINT. It shares PHASCHNG's
#		code: it marks the call in TEMPSW2, which PHASCHNG sets to 1 and
#		2PHSCHNG to 0 or BIT15, with 2, and BELOW4 in
#		PHASE_TABLE_MAINTENANCE.agc skips the RELINT for a 2. Like PHASCHNG,
#		it uses the ITEMP and RUPTREG temporaries, so a caller in an interrupt
#		(a task's commit routine) must hold nothing in them across the call.
#
#		CALLING SEQUENCE
#			INHINT
#			...
#			TC	PHSCHNGX
#			OCT	(PHASE INFORMATION, AS FOR PHASCHNG)
#			...			(RETURNS HERE, STILL INHIBITED)

		BLOCK	02
		SETLOC	FFTAG4
		BANK

		COUNT*	$$/PHASE

PHSCHNGX	INDEX	Q
		CA	0
		INCR	Q
		TS	TEMPSW
		CAF	TWO		# MARKS THE CALL FOR BELOW4: NO RELINT.
		TS	TEMPSW2
		TCF	PHASJUMP

# Copyright:	Public domain.
# Filename:	check.agc
# Purpose:	CHKFAIL, where compiled code goes when a runtime check fails (an
#		array index out of range, say). It does what the program's CHKPOL,
#		an EQUALS, says:
#		1	go on: record the check's code in FAILREG as ALARM does
#			(the first code in FAILREG, the second in FAILREG +1, the
#			most recent in FAILREG +2, with bit 15 set there once there
#			have been more than three), turn on the PROG light, release
#			interrupts, and return past the code;
#		0	abort the program, as a goto abort does (abort.agc), which
#			records the code exactly once.
#
#		FAILREG is empty after power-up, which records no alarm here. A
#		fresh start after a restart keeps it, as Luminary does, so that it
#		still says why.
#
#		CALLING SEQUENCE
#			TC	CHKFAIL
#			OCT	CODE
#			...			(RETURNS HERE, IF CHKPOL IS 1)

		BLOCK	02
		SETLOC	FFTAG4
		BANK

		EBANK=	FAILREG

		COUNT*	$$/CHECK

CHKFAIL		CAF	CHKPOLW
		EXTEND
		BZF	CHKABORT
		TCF	ALARM		# 1, GO ON: ALARM RECORDS IT AND RETURNS PAST THE CODE.

CHKABORT	INHINT			# 0, ABORT THE PROGRAM, WITH THE CODE.
		INDEX	Q
		CA	0
		TC	ABTSTGA
		TCF	ABTGO

CHKPOLW		ADRES	CHKPOL

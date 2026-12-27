# Copyright:	Public domain.
# Filename:	check.agc
# Purpose:	CHKFAIL, where compiled code goes when a runtime check fails (an
#		array index out of range, say). It records the check's code in
#		FAILREG as ALARM does: the first code in FAILREG, the second in
#		FAILREG +1, the most recent in FAILREG +2, with bit 15 set there
#		once there have been more than three. It turns on the PROG light,
#		and releases interrupts, as ALARM does.
#
#		Then it does what the program's CHKPOL, an EQUALS, says: 0 aborts
#		the program with TC EXIT, 1 returns past the code and goes on.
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

CHKABORT	INDEX	Q		# 0, ABORT: RECORD IT, THEN EXIT.
		CA	0
		TC	VARALARM
		TC	EXIT		# EXIT IS IN THE CALLER'S BANK, WHICH IS STILL FB.

CHKPOLW		ADRES	CHKPOL

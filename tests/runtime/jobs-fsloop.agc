# A fresh start that never finishes aborts. PROGINIT counts itself in BOOTS and crashes: a TC loop
# trips the TC trap and a GOJAM. A restart in the middle of a fresh start makes it again, up to
# RSTLIMIT (3) more times; then it aborts with alarm 1110: PROGSAFE, which counts itself in
# SAFES, then every job ended, so the run ends at EXIT.

$runtime/runtime.agc

RSTLIMIT	EQUALS	3
NJOBS		EQUALS	1
NTASKS		EQUALS	0
FAILREG1	EQUALS	FAILREG +1	# FOR THE TEST TO READ.
FAILREG2	EQUALS	FAILREG +2

		SETLOC	END-UE
JWORD		ERASE
JSAVE		ERASE	+1
JCOUNT		ERASE
SLOT1		ERASE	+15D
BOOTS		ERASE
SAFES		ERASE
MAINRUN		ERASE

		BLOCK	03
		SETLOC	FFTAG6
		BANK
		COUNT*	$$/TEST

JOBTAB		DEC	10
		ADRES	SLOT1
		DEC	1
		GENADR	RT1
TASKTAB		EQUALS
JOBPOL		DEC	0		# EACH ROW'S ON_ERROR: ABORT.

		EBANK=	LST1
RT1		2CADR	MAIN

		BANK	05
		COUNT*	$$/TEST

PROGINIT	INCR	BOOTS
SPIN		TC	SPIN

PROGSAFE	INCR	SAFES
		TC	Q

MAIN		INCR	MAINRUN
		TC	ENDOFJOB

EXIT		CA	NEWJOB
		TCF	EXIT

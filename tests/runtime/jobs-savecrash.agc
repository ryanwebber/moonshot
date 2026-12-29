# A save that crashes every time escalates. MAIN's save routine counts its runs in SAVES and
# crashes: a TC loop trips the TC trap and a GOJAM. Each restart counts one against MAIN, the
# running root, before it redoes the save, which crashes again. The runtime lets RSTLIMIT (3)
# such restarts by, and the next ends MAIN, dropping its pending save, through the abort path
# with alarm 1110. J2, which MAIN outranks, then runs, and with nothing left the run ends at EXIT.

$runtime/runtime.agc

RSTLIMIT	EQUALS	3
NJOBS		EQUALS	2
NTASKS		EQUALS	0
FAILREG1	EQUALS	FAILREG +1	# FOR THE TEST TO READ.
FAILREG2	EQUALS	FAILREG +2

		SETLOC	END-UE
JWORD		ERASE	+1
JSAVE		ERASE	+2
JCOUNT		ERASE	+1
SLOT1		ERASE	+15D
SLOT2		ERASE	+15D
RUNS		ERASE
SAVES		ERASE
J2RUN		ERASE

		BLOCK	03
		SETLOC	FFTAG6
		BANK
		COUNT*	$$/TEST

JOBTAB		DEC	20
		ADRES	SLOT1
		DEC	1
		GENADR	RT1
		DEC	10
		ADRES	SLOT2
		DEC	1
		GENADR	RT2
TASKTAB		EQUALS
TASKPOL		EQUALS
JOBPOL		DEC	0		# EACH ROW'S ON_ERROR: ABORT.
		DEC	0

		EBANK=	LST1
RT1		2CADR	MAIN
RT2		2CADR	J2

		BANK	05
		COUNT*	$$/TEST

PROGINIT	TC	JOBSTART
		DEC	2
		TCF	SWRETURN

PROGSAFE	TC	Q

MAIN		INCR	RUNS
		INHINT
		TC	OWNWORD
		DEC	1
		CAF	SAVMADR
		TC	SAVE
		DEC	1
		TC	OWNWORD
		DEC	1
		RELINT
		TC	ENDOFJOB

SAVM		INCR	SAVES
SCRASH		TC	SCRASH
SAVMADR		CADR	SAVM

J2		INCR	J2RUN
		TC	ENDOFJOB

EXIT		CA	NEWJOB
		TCF	EXIT

# A deterministic crash escalates to an abort of the job alone. MAIN counts its run in RUNS and
# crashes: a TC loop trips the TC trap and a GOJAM. Each restart resumes it at its start and it
# crashes again, with no save in between. The runtime lets RSTLIMIT (3) such restarts by, and the
# next ends MAIN through the abort path, with alarm 1110. J2, which MAIN outranks, then runs,
# so the abort ended only MAIN; and with nothing left the run ends at EXIT.

$runtime/runtime.agc

RSTLIMIT	EQUALS	3
NJOBS		EQUALS	2
NTASKS		EQUALS	0
NPROGS		EQUALS	1
FAILREG1	EQUALS	FAILREG +1	# FOR THE TEST TO READ.
FAILREG2	EQUALS	FAILREG +2

		SETLOC	END-UE
JWORD		ERASE	+1
JSAVE		ERASE	+2
JCOUNT		ERASE	+1
SLOT1		ERASE	+15D
SLOT2		ERASE	+15D
BOOTS		ERASE
RUNS		ERASE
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

# THE PROGRAM TABLE: P00 ONLY, SO NO ROW IS IN A PROGRAM (SCHED/SELECT.AGC).
PROGNUM		DEC	0
PROGBIT		OCT	0
PROGABT		DEC	0
JOBPRGS		OCT	0
		OCT	0
TASKPRGS	EQUALS
TASKPER		EQUALS

		BANK	05
		COUNT*	$$/TEST

PROGINIT	INCR	BOOTS
		TC	JOBSTART
		DEC	2
		TCF	SWRETURN

MAIN		INCR	RUNS
CRASH		TC	CRASH

J2		INCR	J2RUN
		TC	ENDOFJOB

EXIT		CA	NEWJOB
		TCF	EXIT

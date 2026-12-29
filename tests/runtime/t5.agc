# The program's T5RUPT task keeps running across a restart. PROGINIT starts T5TASK every 20 ms
# through T5START, and the test forces a GOJAM 0.2 s in. T5TASK counts its runs in T5RUNS; the
# test checks when they come. Luminary's restart sets T5RUPT back to DAPIDLER, which only idles,
# so without the adaptation the task stops at the GOJAM. MAIN yields forever, so the run never
# ends: the test runs for a fixed time.

$runtime/runtime.agc

RSTLIMIT	EQUALS	3
NJOBS		EQUALS	1
NTASKS		EQUALS	0

		SETLOC	END-UE
JWORD		ERASE
JSAVE		ERASE	+1
JCOUNT		ERASE
SLOT1		ERASE	+15D
T5RUNS		ERASE

		BLOCK	03
		SETLOC	FFTAG6
		BANK
		COUNT*	$$/TEST

JOBTAB		DEC	20		# MAIN.
		ADRES	SLOT1
		DEC	1
		GENADR	RT1
JOBPOL		DEC	0		# EACH ROW'S ON_ERROR: ABORT.

		EBANK=	LST1
RT1		2CADR	MAIN

TASKTAB		EQUALS
TASKPOL		EQUALS

		BANK	05
		COUNT*	$$/TEST

PROGINIT	CAF	MS20
		TC	T5START
		EBANK=	LST1
		2CADR	T5TASK
		TCF	SWRETURN

PROGSAFE	TC	Q

MAIN		TC	CHANG1
		TCF	MAIN

T5TASK		INCR	T5RUNS
		TCF	RESUME

EXIT		CA	NEWJOB
		TCF	EXIT

MS20		OCT	37776		# TIME5 OVERFLOWS IN 2 COUNTS OF 10 MS.

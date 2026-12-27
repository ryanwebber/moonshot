# The program's T5RUPT task keeps running across a restart. PROGSTRT starts T5TASK every 20 ms
# through T5START, and the test forces a GOJAM 0.2 s in. T5TASK counts its runs in T5RUNS; the
# test checks when they come. Luminary's restart sets T5RUPT back to DAPIDLER, which only idles,
# so without the adaptation the task stops at the GOJAM.

$runtime/runtime.agc

RSTLIMIT	EQUALS	3
CHKPOL		EQUALS	0

		SETLOC	END-UE
T5RUNS		ERASE

		BANK	05
		COUNT*	$$/TEST

PROGSTRT	CAF	MS20
		TC	T5START
		EBANK=	LST1
		2CADR	T5TASK
		TCF	SWRETURN

PROGSAFE	TC	Q

T5TASK		INCR	T5RUNS
		TCF	RESUME

# Never reached: the test runs for a fixed time.
EXIT		CA	NEWJOB
		TCF	EXIT

MS20		OCT	37776		# TIME5 OVERFLOWS IN 2 COUNTS OF 10 MS.

		BANK	01
		SETLOC	RESTART
		BANK

SIZETAB		TC	NOSPOT -12006
		TC	NOSPOT -12004
		TC	NOSPOT -12006
		TC	NOSPOT -12004
		TC	NOSPOT -12006
		TC	NOSPOT -12004
		TC	NOSPOT -12006
		TC	NOSPOT -12004
		TC	NOSPOT -12006
		TC	NOSPOT -12004
		TC	NOSPOT -12006
		TC	NOSPOT -12004
NOSPOT		EQUALS

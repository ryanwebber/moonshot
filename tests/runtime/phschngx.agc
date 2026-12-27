# PHSCHNGX leaves interrupts as its caller had them. The job inhibits interrupts, puts a task on
# the Waitlist for 10 ms on, raises FLAG, changes phase, and busies itself for about 35 ms before
# it lowers FLAG and releases interrupts. The task copies FLAG into SEEN, plus one so the job can
# tell it has run. If the phase change released interrupts (Luminary's PHASCHNG does), the task
# runs during the busy loop and SEEN is 2; if not, it runs after RELINT and SEEN is 1.

$runtime/runtime.agc

RSTLIMIT	EQUALS	3
CHKPOL		EQUALS	0

		SETLOC	END-UE
FLAG		ERASE
SEEN		ERASE

		BANK	05
		COUNT*	$$/TEST

PROGSTRT	CAF	PRIO20
		TC	NOVAC
		EBANK=	LST1
		2CADR	JOB1
		TCF	SWRETURN

PROGSAFE	TC	Q

JOB1		INHINT
		CAF	ONE
		TC	WAITLIST
		EBANK=	LST1
		2CADR	TASK1
		CAF	ONE
		TS	FLAG
		TC	PHSCHNGX
		OCT	00011		# GROUP 1 TO PHASE 1
		CAF	BUSY
SPIN		CCS	A
		TCF	SPIN
		CAF	ZERO
		TS	FLAG
		RELINT
WAIT		CCS	SEEN
		TCF	EXIT
		TCF	WAIT

EXIT		CA	NEWJOB
		TCF	EXIT

TASK1		CA	FLAG
		AD	ONE
		TS	SEEN
		TC	TASKOVER

BUSY		DEC	1000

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

# Boots the runtime: the fresh start calls PROGSTRT, which starts one job, and the job counts its
# runs in RUNS and ends at EXIT. No restart group is used, so the restart tables are all empty.

$runtime/runtime.agc

		SETLOC	END-UE
RUNS		ERASE

		BANK	05
		COUNT*	$$/TEST

PROGSTRT	CAF	PRIO20
		TC	NOVAC
		EBANK=	LST1
		2CADR	JOB1
		TCF	SWRETURN

PROGSAFE	TC	Q

JOB1		INCR	RUNS
EXIT		CA	NEWJOB
		TCF	EXIT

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

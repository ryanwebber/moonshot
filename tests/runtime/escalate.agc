# A deterministic crash escalates to an abort. JOB1 puts group 1 in phase 1.3, which restarts it
# from the top, counts its run in RUNS, and crashes: a TC loop trips the TC trap and a GOJAM.
# Each restart runs it again and it crashes again, with no commit in between. The runtime lets
# RSTLIMIT (3) such restarts by, and the next is an abort: PROGSAFE, which counts itself in SAFES,
# then POODOO with alarm 1110, which ends the group.

$runtime/runtime.agc

RSTLIMIT	EQUALS	3
CHKPOL		EQUALS	0
FAILREG1	EQUALS	FAILREG +1	# FOR THE TEST TO READ.
FAILREG2	EQUALS	FAILREG +2

		SETLOC	END-UE
BOOTS		ERASE
RUNS		ERASE
SAFES		ERASE

		BANK	05
		COUNT*	$$/TEST

PROGSTRT	INCR	BOOTS
		CAF	PRIO20
		TC	NOVAC
		EBANK=	LST1
		2CADR	JOB1
		TCF	SWRETURN

PROGSAFE	INCR	SAFES
		TC	Q

JOB1		TC	PHASCHNG
		OCT	00031
		INCR	RUNS
CRASH		TC	CRASH

# Never reached: the test runs for a fixed time.
EXIT		CA	NEWJOB
		TCF	EXIT

		BANK	01
		SETLOC	RESTART
		BANK

SIZETAB		TC	NOSPOT -12006
		TC	1.3SPOT -12004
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

1.3SPOT		OCT	20000		# 1.3: JOB1 FROM THE TOP.
		2CADR	JOB1
NOSPOT		EQUALS

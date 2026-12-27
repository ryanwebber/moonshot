# A software restart keeps the engine's outputs. JOB1 turns the engine on through ENGINEON, sets
# THRUST DRIVE as a throttle command does, moves group 1 to phase 1.5, whose restart goes to DONE,
# and calls BAILOUT with a 1202, as an overloaded Executive does. The test reads channels 11 and 14
# at EXIT: the engine-on discrete (11 bit 13) and THRUST DRIVE (14 bit 4) must both be set. In
# Luminary the software restart skips SETINFL and clears THRUST DRIVE. BOOTS counts fresh starts
# and BAILS the bailouts.

$runtime/runtime.agc

RSTLIMIT	EQUALS	3
CHKPOL		EQUALS	0

		SETLOC	END-UE
BOOTS		ERASE
BAILS		ERASE

		BANK	05
		COUNT*	$$/TEST

PROGSTRT	INCR	BOOTS
		CAF	PRIO20
		TC	NOVAC
		EBANK=	LST1
		2CADR	JOB1
		TCF	SWRETURN

PROGSAFE	TC	Q

JOB1		INHINT
		TC	ENGINEON
		CAF	BIT4		# THRUST DRIVE, AS A THROTTLE COMMAND SETS IT.
		EXTEND
		WOR	CHAN14
		RELINT
		TC	PHASCHNG
		OCT	00051
		INCR	BAILS
		TC	BAILOUT
		OCT	1202

DONE		CA	NEWJOB
EXIT		TCF	DONE

		BANK	01
		SETLOC	RESTART
		BANK

SIZETAB		TC	1.2SPOT -12006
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

1.3SPOT		OCT	20000		# 1.3: UNUSED.
		2CADR	JOB1

		OCT	20000		# 1.5: DONE.
		2CADR	DONE

1.2SPOT		EQUALS
NOSPOT		EQUALS

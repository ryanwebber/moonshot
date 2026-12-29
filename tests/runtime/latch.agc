# A software restart keeps the engine's outputs. MAIN turns the engine on through ENGINEON, sets
# THRUST DRIVE as a throttle command does, saves point 2, DONE, and calls BAILOUT with a 1202, as
# an overloaded scheduler would. The test reads channels 11 and 14 at EXIT: the engine-on
# discrete (11 bit 13) and THRUST DRIVE (14 bit 4) must both be set. In Luminary the software
# restart skips SETINFL and clears THRUST DRIVE. BOOTS counts fresh starts and BAILS the
# bailouts.

$runtime/runtime.agc

RSTLIMIT	EQUALS	3
NJOBS		EQUALS	1
NTASKS		EQUALS	0

		SETLOC	END-UE
JWORD		ERASE
JSAVE		ERASE	+1
JCOUNT		ERASE
SLOT1		ERASE	+15D
BOOTS		ERASE
BAILS		ERASE

		BLOCK	03
		SETLOC	FFTAG6
		BANK
		COUNT*	$$/TEST

JOBTAB		DEC	20		# MAIN.
		ADRES	SLOT1
		DEC	2
		GENADR	RT1
JOBPOL		DEC	0		# EACH ROW'S ON_ERROR: ABORT.

		EBANK=	LST1
RT1		2CADR	MAIN
		2CADR	DONE

TASKTAB		EQUALS

		BANK	05
		COUNT*	$$/TEST

PROGINIT	INCR	BOOTS
		TCF	SWRETURN

PROGSAFE	TC	Q

MAIN		INHINT
		TC	ENGINEON
		CAF	BIT4		# THRUST DRIVE, AS A THROTTLE COMMAND SETS IT.
		EXTEND
		WOR	CHAN14
		TC	OWNWORD
		DEC	1
		CAF	SAVMADR
		TC	SAVE
		DEC	1
		TC	OWNWORD
		DEC	1
		RELINT
		INCR	BAILS
		TC	BAILOUT
		OCT	1202

SAVM		CAF	TWO		# POINT 2: DONE.
		TS	JWORD
		TCF	SWRETURN
SAVMADR		CADR	SAVM

DONE		TC	ENDOFJOB

EXIT		CA	NEWJOB
		TCF	EXIT

# A save redone with its own word set. MAIN has two points. At point 1 it stages OUT's new value
# and saves; the save writes MAIN's word (2, point 2), then OUT. A GOJAM between the
# word's write and the write of OUT (at SAVWROTE) finds the save pending: REDOSAVS runs it again
# from the top, and MAIN resumes at point 2, which counts ENTERED and ends. A GOJAM before the
# save resumes MAIN at point 1, which runs again. A fresh start counts BOOTS.

$runtime/runtime-jobs.agc

RSTLIMIT	EQUALS	3
CHKPOL		EQUALS	0
NJOBS		EQUALS	1
NTASKS		EQUALS	0

		SETLOC	END-UE
JWORD		ERASE
JSAVE		ERASE	+1
JCOUNT		ERASE
SLOT1		ERASE	+15D
BOOTS		ERASE
STATE1N		ERASE
STAGE		ERASE
OUT		ERASE
ENTERED		ERASE

		BLOCK	03
		SETLOC	FFTAG6
		BANK
		COUNT*	$$/TEST

JOBTAB		DEC	10
		ADRES	SLOT1
		DEC	2
		GENADR	RT1
TASKTAB		EQUALS

		EBANK=	LST1
RT1		2CADR	STATE1
		2CADR	STATE2

		BANK	05
		COUNT*	$$/TEST

D5		DEC	5

PROGINIT	INCR	BOOTS
		TCF	SWRETURN

PROGSAFE	TC	Q

STATE1		INCR	STATE1N
		CAF	D5
		TS	STAGE
BEFORE		INHINT
		TC	OWNWORD
		DEC	1
		CAF	SAV1ADR
		TC	SAVE
		DEC	1
		TC	OWNWORD
		DEC	1
		RELINT
		TCF	STATE2

SAV1		CAF	TWO
		TS	JWORD
SAVWROTE	CA	STAGE		# OUT IS 5 ONLY IF THE SAVE WAS REDONE.
		TS	OUT
		TCF	SWRETURN
SAV1ADR		CADR	SAV1

STATE2		INCR	ENTERED
		TC	ENDOFJOB

EXIT		CA	NEWJOB
		TCF	EXIT

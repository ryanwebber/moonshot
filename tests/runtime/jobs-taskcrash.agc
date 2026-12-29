# A task that crashes every run escalates. PROGINIT arms TSK1 for 10 cs on; MAIN ends at once.
# TSK1 counts its runs in TRUNS and crashes: a TC loop trips the TC trap and a GOJAM. Each
# restart counts one against TSK1, the running root, and links its entry again, still armed and
# due, so it runs and crashes again. The runtime lets RSTLIMIT (3) such restarts by, and the next
# disarms TSK1 through the abort path with alarm 1110; with nothing left the run ends at EXIT.

$runtime/runtime.agc

RSTLIMIT	EQUALS	3
NJOBS		EQUALS	1
NTASKS		EQUALS	1
FAILREG1	EQUALS	FAILREG +1	# FOR THE TEST TO READ.
FAILREG2	EQUALS	FAILREG +2

		SETLOC	END-UE
JWORD		ERASE
JSAVE		ERASE	+1
JCOUNT		ERASE
SLOT1		ERASE	+15D
T1ENT		ERASE	+4
MAINRUN		ERASE
TRUNS		ERASE
DUE		ERASE	+1

		BLOCK	03
		SETLOC	FFTAG6
		BANK
		COUNT*	$$/TEST

JOBTAB		DEC	10
		ADRES	SLOT1
		DEC	1
		GENADR	RT1
JOBPOL		DEC	0		# EACH ROW'S ON_ERROR: ABORT.

		EBANK=	LST1
RT1		2CADR	MAIN

TASKTAB		2CADR	TSK1
		ADRES	T1ENT
TASKPOL		DEC	0		# EACH TASK ROW'S ON_ERROR: ABORT.

		BANK	05
		COUNT*	$$/TEST

TEN10		DEC	10

PROGINIT	EXTEND
		DCA	TIME2
		DXCH	DUE
		CAF	TEN10
		TS	L
		CAF	ZERO
		DAS	DUE
		EXTEND
		DCA	DUE
		TC	TASKARM
		DEC	1
		TCF	SWRETURN

PROGSAFE	TC	Q

MAIN		INCR	MAINRUN
		TC	ENDOFJOB

TSK1		INCR	TRUNS
TCRASH		TC	TCRASH

EXIT		CA	NEWJOB
		TCF	EXIT

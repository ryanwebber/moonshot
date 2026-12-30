# BZF and BZMF both ways, with interrupts inhibited: EXTEND takes 1 MCT, and the branch 1 when it
# jumps and 2 when it falls through. BZFJ to BZFJT, and each of the others to its T, is
# one EXTEND and its branch.
NEWJOB		=	67

		SETLOC	4000
GOJAM		INHINT
		CA	ZERO
BZFJ		EXTEND
		BZF	BZFJT
		TCF	FAIL
BZFJT		CA	ONE
BZFF		EXTEND
		BZF	FAIL
BZFFT		CA	MONE
BZMFJ		EXTEND
		BZMF	BZMFJT
		TCF	FAIL
BZMFJT		CA	ONE
BZMFF		EXTEND
		BZMF	FAIL
BZMFFT		CA	NEWJOB
EXIT		CA	NEWJOB
		TCF	EXIT
FAIL		CA	NEWJOB
		TCF	FAIL

ZERO		OCT	0
ONE		OCT	1
MONE		OCT	77776

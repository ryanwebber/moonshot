# Straight-line code with interrupts inhibited: FROM to TO is three 2-MCT instructions.
NEWJOB		=	67
		SETLOC	68
X		ERASE

		SETLOC	4000
GOJAM		INHINT
		CA	ONE
FROM		CA	ONE
		AD	ONE
		TS	X
TO		CA	NEWJOB
EXIT		CA	NEWJOB
		TCF	EXIT

ONE		OCT	1

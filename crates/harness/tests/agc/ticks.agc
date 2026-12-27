# Waits for TIME1 to tick, waits most of the way to the next timer tick (TIME5, 16 scaler steps
# or about 427 MCTs later), then runs through a chain of one-MCT TCFs that the tick falls in.
# A test stops at every link of the chain and checks that it stopped at each once.
NEWJOB		=	67
A		=	0
TIME1		=	25
		SETLOC	68
LAST		ERASE

		SETLOC	4000
GOJAM		INHINT
		CA	TIME1
		TS	LAST
POLL		CS	TIME1
		AD	LAST
		EXTEND
		BZF	POLL
		CAF	DELAY
WAIT		CCS	A
		TCF	WAIT
C1		TCF	C2
C2		TCF	C3
C3		TCF	C4
C4		TCF	C5
C5		TCF	C6
C6		TCF	C7
C7		TCF	C8
C8		TCF	C9
C9		TCF	C10
C10		TCF	C11
C11		TCF	C12
C12		TCF	C13
C13		TCF	C14
C14		TCF	C15
C15		TCF	C16
C16		TCF	EXIT
EXIT		CA	NEWJOB
		TCF	EXIT
DELAY		DEC	137		# PUTS THE TICK AT C5 (135 TO 138 ALL LAND IN THE CHAIN)

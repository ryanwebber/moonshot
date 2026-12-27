# Counts its boots in BOOTS (erasable survives a restart). A test forces a restart at READY.
NEWJOB		=	67
		SETLOC	68
BOOTS		ERASE

		SETLOC	4000
GOJAM		INHINT
		INCR	BOOTS
READY		CA	NEWJOB
EXIT		CA	NEWJOB
		TCF	EXIT

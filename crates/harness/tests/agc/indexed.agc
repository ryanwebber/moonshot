# Counts its boots in BOOTS. A test forces a restart at READY, just after an INDEX: if the INDEX
# survived the GOJAM, the first instruction would increment OTHER instead.
NEWJOB		=	67
		SETLOC	68
BOOTS		ERASE
OTHER		ERASE
STEP		ERASE

		SETLOC	4000
GOJAM		INCR	BOOTS
		INHINT
		CA	ONE
		TS	STEP
		INDEX	STEP
READY		CA	NEWJOB
EXIT		CA	NEWJOB
		TCF	EXIT
ONE		OCT	1

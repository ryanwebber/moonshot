# Counts its boots in BOOTS. The first boot hangs with interrupts inhibited, so the rupt lock
# alarm (no interrupt for 140 ms) restarts it; the second goes to EXIT.
NEWJOB		=	67
		SETLOC	68
BOOTS		ERASE

		SETLOC	4000
GOJAM		INHINT
		INCR	BOOTS
		CS	BOOTS
		AD	ONE
		EXTEND
		BZF	HANG		# BOOTS = 1
EXIT		CA	NEWJOB
		TCF	EXIT

HANG		CA	NEWJOB
		TCF	HANG

ONE		OCT	1

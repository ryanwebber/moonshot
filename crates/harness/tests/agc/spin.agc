# Never reaches EXIT, and never restarts: it tickles the night watchman with CA (a CS would
# count as a TC, and a loop of nothing but TCs trips the TC trap alarm), and it takes a T3RUPT
# every 40 ms, so the rupt lock alarm stays quiet.
NEWJOB		=	67
TIME1		=	25
TIME3		=	26

		SETLOC	4000
GOJAM		INHINT		# 4000, then one vector of four words per interrupt
		TCF	START
		NOOP
		NOOP
		RESUME		# T6RUPT
		NOOP
		NOOP
		NOOP
		RESUME		# T5RUPT
		NOOP
		NOOP
		NOOP
		CAF	O37774	# T3RUPT
		TS	TIME3
		RESUME
		NOOP
		RESUME		# T4RUPT
		NOOP
		NOOP
		NOOP
		RESUME		# KEYRUPT1
		NOOP
		NOOP
		NOOP
		RESUME		# KEYRUPT2
		NOOP
		NOOP
		NOOP
		RESUME		# UPRUPT
		NOOP
		NOOP
		NOOP
		RESUME		# DOWNRUPT
		NOOP
		NOOP
		NOOP
		RESUME		# RADARUPT
		NOOP
		NOOP
		NOOP
		RESUME		# RUPT10
		NOOP
		NOOP
		NOOP

START		CAF	O37774
		TS	TIME3
		RELINT
SPIN		CA	NEWJOB
		TCF	SPIN

EXIT		TCF	EXIT

O37774		OCT	37774

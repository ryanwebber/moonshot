# Asks the landing radar for three readings (patch 0028), as Luminary's RADSTALL does: at 0.5 s
# range (select 7 with the activity bit, channel 13 = 17), at 0.7 s velocity Y (15), at 0.9 s
# velocity Z (16). Each RADARUPT stores RNRAD and channels 13 and 33 in the next of GOT1-3,
# GOTCHA1-3 and GOTCHB1-3, and counts itself in N. Then it spins, with a T3RUPT every 40 ms as
# spin.agc does. Both handlers keep A, so the waits can't branch on a clobbered A.
ARUPT		=	10
Q		=	2
NEWJOB		=	67
TIME1		=	25
TIME3		=	26
RNRAD		=	46
N		=	100
GOT1		=	101
GOT2		=	102
GOT3		=	103
GOTCHA1		=	104
GOTCHA2		=	105
GOTCHA3		=	106
GOTCHB1		=	107
GOTCHB2		=	110
GOTCHB3		=	111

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
		TS	ARUPT	# T3RUPT
		CAF	O37774
		TS	TIME3
		TCF	RUPTEND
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
		TS	ARUPT	# RADARUPT
		TCF	RADAR
		NOOP
		NOOP
		RESUME		# RUPT10
		NOOP
		NOOP
		NOOP

RADAR		CA	RNRAD
		INDEX	N
		TS	GOT1
		EXTEND
		READ	13
		INDEX	N
		TS	GOTCHA1
		EXTEND
		READ	33
		INDEX	N
		TS	GOTCHB1
		INCR	N
RUPTEND		CA	ARUPT
		RESUME

START		CAF	O37774
		TS	TIME3
		CA	ZERO
		TS	N
		RELINT
		CAF	D50
		TC	UNTIL
		CAF	O17
		TC	REQUEST
		CAF	D70
		TC	UNTIL
		CAF	O15
		TC	REQUEST
		CAF	D90
		TC	UNTIL
		CAF	O16
		TC	REQUEST
SPIN		CA	NEWJOB
		TCF	SPIN

# Waits until TIME1 reaches A.
UNTIL		TS	WHEN
UNTIL2		CA	NEWJOB
		CS	TIME1
		AD	WHEN
		EXTEND
		BZMF	UNTILQ
		TCF	UNTIL2
UNTILQ		RETURN

# Sets channel 13 bits 1-4 to A: the select and the activity bit.
REQUEST		INHINT
		TS	REQ
		CAF	O77760
		EXTEND
		WAND	13
		CA	REQ
		EXTEND
		WOR	13
		RELINT
		RETURN

WHEN		=	112
REQ		=	113
EXIT		TCF	EXIT

ZERO		OCT	0
O37774		OCT	37774
O15		OCT	15
O16		OCT	16
O17		OCT	17
O77760		OCT	77760
D50		DEC	50
D70		DEC	70
D90		DEC	90

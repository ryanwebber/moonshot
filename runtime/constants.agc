# Copyright:	Public domain.
# Filename:	constants.agc
# Purpose:	The fixed-fixed constants the runtime's Luminary sources use that
#		Luminary keeps in Pinball and T4RUPT, which the runtime
#		doesn't have. Each is copied with its name, value and
#		comment from the file named above it; the few that are
#		instructions there are written as OCT here, with the same value.
#		FIXED-FIXED_CONSTANT_POOL.agc's EQUALS list names most of them.

		BLOCK	02
		SETLOC	FFTAG4
		BANK

		COUNT*	$$/CONST

# FROM PINBALL_GAME__BUTTONS_AND_LIGHTS.agc.

R1D1		OCT	16		# THESE 3 CONSTANTS FORM A PACKED TABLE.
R2D1		OCT	11		# DONT SEPARATE.
HI5		OCT	76000		# MUST STAY HERE
CHRPRIO		OCT	30000		# EXEC PRIORITY OF CHARIN
LOW11		OCT	3777
LOW8		OCT	377
VD1		OCT	23		# THESE 3 CONSTANTS FORM A PACKED TABLE.
MD1		OCT	25
BINCON		DEC	10

# FROM T4RUPT_PROGRAM.agc (THE PART OF IT THE RUNTIME CUTS).

RELTAB11	OCT	60000

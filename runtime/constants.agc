# Copyright:	Public domain.
# Filename:	constants.agc
# Purpose:	The fixed-fixed constants the runtime's Luminary sources use that
#		Luminary keeps in the Interpreter and in Pinball, which the
#		runtime doesn't have. Each is copied with its name, value and
#		comment from the file named above it; the few that are
#		instructions there are written as OCT here, with the same value.
#		FIXED-FIXED_CONSTANT_POOL.agc's EQUALS list names most of them.

		BLOCK	02
		SETLOC	FFTAG4
		BANK

		COUNT*	$$/CONST

# FROM INTERPRETER.agc.

LOW7		OCT	177
OCT40001	OCT	40001		# THERE: CS 1 AT DIRADRES +1.
REVCNT		OCT	6		# WORDS, SCALAR TAKES 6.
OCTAL3		OCT	3		# 2 IN DP, AND 3 IN TP.
FBANKMSK	EQUALS	BANKMASK

Q+1		INDEX	Q
		TC	1

NEG		INDEX	Q		# IF FIRST NON-ZERO REGISTER WAS NEGATIVE.
		TC	2

Q+2		=	NEG

# FROM PINBALL_GAME__BUTTONS_AND_LIGHTS.agc.

R2D1		OCT	11		# DONT SEPARATE.
HI5		OCT	76000		# MUST STAY HERE
CHRPRIO		OCT	30000		# EXEC PRIORITY OF CHARIN
VD1		OCT	23		# THESE 3 CONSTANTS FORM A PACKED TABLE.
MD1		OCT	25
BINCON		DEC	10

# FROM T4RUPT_PROGRAM.agc (THE PART OF IT THE RUNTIME CUTS).

RELTAB11	OCT	60000

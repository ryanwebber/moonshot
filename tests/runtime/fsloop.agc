# A program whose fresh start never finishes: PROGSTRT counts its runs in BOOTS, then spins on a
# TCF until the TC trap restarts the computer. The fresh start runs again RSTLIMIT (3) times
# after the first, and then the restart path aborts with alarm 1110 and idles.

$runtime/runtime.agc

RSTLIMIT	EQUALS	3

		SETLOC	END-UE
BOOTS		ERASE
FAILREG1	EQUALS	FAILREG +1	# FOR A TEST TO READ.
FAILREG2	EQUALS	FAILREG +2

		BANK	05
		COUNT*	$$/TEST

PROGSTRT	INCR	BOOTS
SPIN		TCF	SPIN		# NOTHING BUT TCS: THE TC TRAP.

PROGSAFE	TC	Q

EXIT		CA	NEWJOB
		TCF	EXIT

		BANK	01
		SETLOC	RESTART
		BANK

SIZETAB		TC	NOSPOT -12006
		TC	NOSPOT -12004
		TC	NOSPOT -12006
		TC	NOSPOT -12004
		TC	NOSPOT -12006
		TC	NOSPOT -12004
		TC	NOSPOT -12006
		TC	NOSPOT -12004
		TC	NOSPOT -12006
		TC	NOSPOT -12004
		TC	NOSPOT -12006
		TC	NOSPOT -12004

NOSPOT		EQUALS

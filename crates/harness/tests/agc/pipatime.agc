# $pipa::read's sequence (crates/compiler/src/stdlib/pipa.moon), placed at a known cycle: it waits
# for TIME1 to step, spins DELAY times round a three-MCT loop, then reads the PIPAs, TIME2/TIME1,
# the scaler's channel 4 and TIME2/TIME1 again, as `read` does, and stops. The test sets DELAY and
# checks the time the read reports against the cycle it came at.
NEWJOB		=	67
A		=	0
Q		=	2
TIME2		=	24
TIME1		=	25
PIPAX		=	37
PIPAY		=	40
PIPAZ		=	41
LOSCALAR	=	4
		SETLOC	68
AT		ERASE	+1
AGAIN		ERASE	+1
SCAL		ERASE
ATLO		EQUALS	AT +1
AGAINLO		EQUALS	AGAIN +1

		SETLOC	4000
GOJAM		INHINT
		CA	TIME1
		TS	SCAL
POLL		CS	TIME1
		AD	SCAL
		EXTEND
		BZF	POLL
		CAF	DELAY
WAIT		CCS	A
		TCF	WAIT
READ		CA	PIPAX
		TS	SCAL
		CA	PIPAY
		TS	SCAL
		CA	PIPAZ
		TS	SCAL
		EXTEND
		DCA	TIME2
		DXCH	AT
		TC	READSCAL
		MASK	LOW
		XCH	SCAL
		EXTEND
		DCA	TIME2
		DXCH	AGAIN
EXIT		CA	NEWJOB
		TCF	EXIT
READSCAL	EXTEND			# AS RUNTIME/HARDWARE.AGC'S
		READ	LOSCALAR
		TC	Q
LOW		OCT	37
DELAY		DEC	0

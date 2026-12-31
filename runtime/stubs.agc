# Copyright:	Public domain.
# Filename:	stubs.agc
# Purpose:	Handlers for the interrupts whose Luminary programs the runtime doesn't
#		have yet: T6RUPT, UPRUPT, DOWNRUPT, the radar
#		and RUPT10. Each just resumes. INTERRUPT_LEAD_INS.agc keeps Luminary's
#		lead-ins to them, so a later phase replaces a stub with the real handler
#		without touching the vectors. yaAGC needs every vector to go somewhere.

		BLOCK	02
		SETLOC	FFTAG4
		BANK

		COUNT*	$$/STUBS

# ENTERED FROM A LEAD-IN THAT DID DXCH ARUPT, THEN XCH BBANK: A HOLDS THE INTERRUPTED BBANK.

UPRUPT		TS	BANKRUPT
		TCF	NOQRSM
DODOWNTM	EQUALS	UPRUPT
RADAREAD	EQUALS	UPRUPT
PITFALL		EQUALS	UPRUPT

# ENTERED FROM THE T6RUPT LEAD-IN'S DTCB: L HOLDS THE INTERRUPTED BBANK.

DOT6RUPT	LXCH	BANKRUPT
		TCF	NOQRSM

# Copyright:	Public domain.
# Filename:	stubs.agc
# Purpose:	Handlers for the interrupts whose Luminary programs the runtime doesn't
#		have yet: T6RUPT, the DSKY keys, MARKRUPT, UPRUPT, DOWNRUPT, the radar
#		and RUPT10. Each just resumes. INTERRUPT_LEAD_INS.agc keeps Luminary's
#		lead-ins to them, so a later phase replaces a stub with the real handler
#		without touching the vectors. yaAGC needs every vector to go somewhere.

		BLOCK	02
		SETLOC	FFTAG4
		BANK

		COUNT*	$$/STUBS

# ENTERED FROM A LEAD-IN THAT DID DXCH ARUPT, THEN XCH BBANK: A HOLDS THE INTERRUPTED BBANK.

KEYRUPT1	TS	BANKRUPT
		TCF	NOQRSM
MARKRUPT	EQUALS	KEYRUPT1
UPRUPT		EQUALS	KEYRUPT1
DODOWNTM	EQUALS	KEYRUPT1
RADAREAD	EQUALS	KEYRUPT1
PITFALL		EQUALS	KEYRUPT1

# ENTERED FROM THE T6RUPT LEAD-IN'S DTCB: L HOLDS THE INTERRUPTED BBANK.

DOT6RUPT	LXCH	BANKRUPT
		TCF	NOQRSM

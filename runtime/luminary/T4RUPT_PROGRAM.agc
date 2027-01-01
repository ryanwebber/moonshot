### FILE="Main.annotation"
## Copyright:   Public domain.
## Filename:    T4RUPT_PROGRAM.agc
## Purpose:     Part of the source code for Luminary 1A build 099.
##              It is part of the source code for the Lunar Module's (LM)
##              Apollo Guidance Computer (AGC), for Apollo 11.
## Assembler:   yaYUL
## Contact:     Hartmuth Gutsche <hgutsche@xplornet.com>.
## Website:     www.ibiblio.org/apollo.
## Pages:       155-189
## Mod history: 2009-05-19 HG   Transcribed from page images.
##		2010-12-31 JL	Fixed page number comment.
##		2011-01-06 JL	Fixed indentation of TNONTEST. Fixed pseudo-label indentation.
##		2016-12-13 RSB	Proofed text comments with octopus/ProoferComments
##				and corrected the errors found.
##		2017-01-26 RSB	Back-ported comment-text fixes found while
##				proofing corresponding Luminary 69 file.	
##		2017-01-28 RSB	WTIH -> WITH.
##		2017-02-08 RSB	Comment-text fixes identified while proofing Artemis 72.
##		2017-03-03 RSB	Fixed comment-text errors identified while proofing
##				Luminary 116.
##
## This source code has been transcribed or otherwise adapted from
## digitized images of a hardcopy from the MIT Museum.  The digitization
## was performed by Paul Fjeld, and arranged for by Deborah Douglas of
## the Museum.  Many thanks to both.  The images (with suitable reduction
## in storage size and consequent reduction in image quality as well) are
## available online at www.ibiblio.org/apollo.  If for some reason you
## find that the images are illegible, contact me at info@sandroid.org
## about getting access to the (much) higher-quality images which Paul
## actually created.
##
## Notations on the hardcopy document read, in part:
##
##       Assemble revision 001 of AGC program LMY99 by NASA 2021112-61
##       16:27 JULY 14, 1969 

## MOONSHOT: T4RUPT is cut to its clock and the DSKY. Luminary's T4RUPT also watched the PROCEED
## button and ran the RCS, rendezvous radar, IMU and DAP monitors in turn (T4JUMP); those belong to
## pinball and to subsystems the runtime doesn't have yet. What is left is Luminary's DSPOUT as it
## flew: every 120 MS (20 MS while a display goes out) it sends one changed DSPTAB word to the DSKY
## on channel 10, and the lamps in DSPTAB +11D. The restart path initialises its words as
## Luminary's STARTSB2 did (sched/restart.agc, RSTHW).

## Page 155
		BANK	01

		COUNT*	$$/T4RPT
T4RUPT		TS	BANKRUPT

		EXTEND
		QXCH	QRUPT

		CCS	DSRUPTSW	# GOES 7(-1)0 AROUND AND AROUND
		TCF	NORMT4 +1
		TCF	NORMT4

		TCF	QUIKDSP

NORMT4		CAF	SEVEN
		TS	DSRUPTSW	# MOONSHOT: AND NOT RUPTREG1, WHICH ONLY T4JUMP READ.

		BLOCK	02
		SETLOC	FFTAG4
		BANK

		COUNT*	$$/T4RPT
		# RELTAB IS A PACKED TABLE. RELAYWORD CODE IN UPPER 4 BITS, RELAY CODE
		# IN LOWER 5 BITS.

RELTAB		OCT	04025
		OCT	10003
		OCT	14031
		OCT	20033
		OCT	24017
		OCT	30036
		OCT	34034
		OCT	40023
		OCT	44035
		OCT	50037
		OCT	54000
RELTAB11	OCT	60000

## Page 156
		# SWITCHED-BANK PORTION.

		BANK	01

		COUNT*	$$/T4RPT
CDRVE		CCS	DSPTAB +11D
		TC	DSPOUT
		TC	DSPOUT

		CA	DSPTAB +11D	# MOONSHOT: LUMINARY'S XCH LEFT CCS'S |X|-1 HERE UNTIL
					# THE TS, SO A GOJAM BETWEEN LIT LAMPS RSTHW KEEPS.
		MASK	LOW11
		TS	DSPTAB +11D
		AD	RELTAB11
		EXTEND
		WRITE	OUT0
		TC	HANG20

## Page 157
		# DSPOUT PROGRAM. PUTS OUT DISPLAYS.

DSPOUTSB	TS	NOUT
		CS	ZERO
		TS	DSRUPTEM	# SET TO -0 FOR 1ST PASS THRU DSPTAB
		XCH	DSPCNT
		AD	NEG0		# TO PREVENT +0
		TS	DSPCNT
DSPSCAN		INDEX	DSPCNT
		CCS	DSPTAB
		CCS	DSPCNT		# IF DSPTAB ENTRY +, SKIP
		TCF	DSPSCAN	-2	# IF DSPCNT +, TRY AGAIN
		TCF	DSPLAY		# IF DSPTAB ENTRY -, DISPLAY
TABLNTH		OCT	12		# DEC 10  LENGTH OF DSPTAB
		CCS	DSRUPTEM	# IF DSRUPTEM=+0, 2ND PASS THRU DSPTAB
120MRUPT	DEC	16372		# (DSPCNT = 0).  +0 INTO NOUT.
		TS	NOUT
		TC	Q
		TS	DSRUPTEM	# IF DSRUPTEM=-0, 1ST PASS THRU DSPTAB
		CAF	TABLNTH		# (DSPCNT=0).+0 INTO DSRUPTEM. PASS AGAIN
		TCF	DSPSCAN -1

DSPLAY		AD	ONE
		INDEX	DSPCNT
		TS	DSPTAB		# REPLACE POSITIVELY
		MASK	LOW11		# REMOVE BITS 12 TO 15
		TS	DSRUPTEM
		CAF	HI5
		INDEX	DSPCNT
		MASK	RELTAB		# PICK UP BITS 12 TO 15 OF RELTAB ENTRY
		AD	DSRUPTEM
		EXTEND
		WRITE	OUT0

		TCF	Q+1

DSPOUT		CCS	FLAGWRD5	# IS DSKY FLAG ON
		CAF	ZERO		# NO
		TCF	NODSPOUT	# NO
		CCS	NOUT		# YES
		TC	DSPOUTSB
		TCF	NODSPOUT	# NO DISPLAY REQUESTS

HANG20		CS	14,11,9
		ADS	DSRUPTSW

		CAF	20MRUPT

SETTIME4	TS	TIME4

		TCF	PINT4		# MOONSHOT: PINBALL'S TICK (PINBALL.AGC), NOT T4JUMP.

20MRUPT		=	OCT37776	# (DEC 16382)

## Page 160
		# ADDITIONAL ROUTINES FOR 20MS. KEYBOARD ACTIVITY

NODSPOUT	EXTEND
		WRITE	OUT0

		CAF	120MRUPT	#SET FOR NEXT CDRIVE
		TCF	SETTIME4

QUIKDSP		CAF	BIT14
		MASK	DSRUPTSW
		EXTEND
		BZF	QUIKOFF		# WROTE LAST TIME, NOW TURN OFF RELAYS.

		CCS	NOUT
		TC	DSPOUTSB
		TCF	NODSPY		# NOUT=0 OR BAD RETURN FROM DSPOUTSB
		CS	BIT14		# GOOD RETURN (WE DISPLAYED SOMETHING)
QUIKRUPT	ADS	DSRUPTSW

		CAF	20MRUPT
		TS	TIME4

		CAF	BIT9
		ADS	DSRUPTSW

		TC	RESUME

NODSPY		EXTEND
		WRITE	OUT0

SYNCT4		CAF	20MRUPT
		ADS	TIME4

		CAF	BIT9
		ADS	DSRUPTSW

		CCS	DSRUPTSW
		TC	RESUME
OCT37737	OCT	37737
		TC	SYNCT4
		TC	RESUME

QUIKOFF		EXTEND
		WRITE	OUT0
		CAF	BIT14		# RESET DSRUPTSW TO SEND DISPLAY NEXT PASS
		TCF	QUIKRUPT

14,11,9		OCT	22400

# DSPRST: THE END OF RSTHW (SCHED/RESTART.AGC), WHICH JUMPS HERE AND BACK TO RSTHW2 BY
# DTCB, TO KEEP ITS Q: THE DISPLAY WORDS AS LUMINARY'S STARTSB2 SET THEM, EVERY ROW QUEUED
# BLANK. IN BANK 01, AS BANK 04 IS FULL.

DSPRST		CA	9,6,4		# LEAVE PROG ALARM, GIMBAL LOCK, NO ATT
		MASK	DSPTAB +11D	# LAMPS INTACT ON HARDWARE RESTART
		AD	BIT15
		XCH	DSPTAB +11D
		CAF	ZERO
		TS	DSRUPTSW
		TS	DSPCNT
		CAF	NOUTCON
		TS	NOUT
		CAF	TEN
DSPOFF		TS	SCHCNT		# BLANK THE DISPLAY (MOONSHOT: SCHCNT, NOT MPAC,
		CS	BIT12		# WHICH IS THE RUNNING JOB'S).
		INDEX	SCHCNT
		TS	DSPTAB
		CCS	SCHCNT
		TCF	DSPOFF
		CAF	ZERO		# MOONSHOT: PINBALL'S WORDS, AS STARTSB2 CLEARS THEM, AND
		EXTEND			# THE SUPERBANK, WHICH A GOJAM DOESN'T RESET AND PINBALL'S
		WRITE	SUPERBNK	# DSKY JOB MAY HAVE LEFT SET.
		CAF	EBANK7
		TS	EBANK
		EBANK=	PINE7
		CAF	ZERO
		TS	DNINDEX		# THE DOWNLIST AT ITS ID (DOWNLINK.AGC), AND
		TS	PINE7		# PINE7 TO PINKEEP -1, UNROLLED: 35 MCT, NOT A
		TS	PINE7	+1D	# LOOP'S 186, WHICH EVERY RESTART PAYS.
		TS	PINE7	+2D
		TS	PINE7	+3D
		TS	PINE7	+4D
		TS	PINE7	+5D
		TS	PINE7	+6D
		TS	PINE7	+7D
		TS	PINE7	+8D
		TS	PINE7	+9D
		TS	PINE7	+10D
		TS	PINE7	+11D
		TS	PINE7	+12D
		TS	PINE7	+13D
		TS	PINE7	+14D
		TS	PINE7	+15D
		TS	PINE7	+16D
		TS	PINE7	+17D
		TS	PINE7	+18D
		TS	PINE7	+19D
		TS	PINE7	+20D
		TS	PINE7	+21D
		TS	PINE7	+22D
		TS	PINE7	+23D
		TS	PINE7	+24D
		TS	PINE7	+25D
		TS	PINE7	+26D
		TS	PINE7	+27D
		TS	PINE7	+28D
		TS	PINE7	+29D
		TS	PINE7	+30D
		TS	PINE7	+31D
		TS	PINE7	+32D
		TS	PINE7	+33D
		TS	PINE7	+34D
		CS	VD1		# NO DIGIT IN BEFORE A VERB OR NOUN KEY.
		TS	DSPCOUNT
		EXTEND
		DCA	RSTHW2AD
		DTCB

9,6,4		OCT	450
		EBANK=	LST1
RSTHW2AD	2CADR	RSTHW2


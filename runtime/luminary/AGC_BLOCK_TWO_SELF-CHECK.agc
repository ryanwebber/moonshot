### FILE="Main.annotation"
## Copyright:	Public domain.
## Filename:	AGC_BLOCK_TWO_SELF_CHECK.agc
## Purpose: 	Part of the source code for Luminary 1A build 099.
##		It is part of the source code for the Lunar Module's (LM)
##		Apollo Guidance Computer (AGC), for Apollo 11.
## Assembler:	yaYUL
## Contact:	Onno Hommes <ohommes@cmu.edu>.
## Website:	www.ibiblio.org/apollo.
## Pages:	1284-1293
## Mod history:	2009-05-27 OH	Transcribed from page images.
##		2016-12-17 RSB	Proofed text comments with octopus/ProoferComments
##				and corrected the errors found.
##		2017-01-28 RSB	WTIH -> WITH.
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
##	Assemble revision 001 of AGC program LMY99 by NASA 2021112-61
##	16:27 JULY 14, 1969 

## MOONSHOT: only the backup idle loop is kept: the Executive idles in SELFCHK when no job is
## ready. The erasable and fixed memory checks (ERASCHK, ROPECHK), SHOW-BANKSUM and the error
## reporting are cut, so every SMODE other than +0 is the idle loop.

## Page 1284
# PROGRAM DESCRIPTION				DATE   20 DECEMBER 1967
# PROGRAM NAME - SELF-CHECK			LOG SECTION  AGC BLOCK TWO SELF-CHECK
#
# FUNCTIONAL DESCRIPTION
#	PROGRAM HAS TWO MAIN PARTS.  THE FIRST IS SELF-CHECK WHICH RUNS AS A ZERO PRIORITY JOB WITH NO CORE SET, AS
#	PART OF THE BACK-UP IDLE LOOP.
#
#		+0		NO CHECK, PUTS COMPUTER INTO THE BACKUP IDLE LOOP.
#
# ERASABLE INITIALIZATION REQUIRED
#	ACCOMPLISHED BY FRESH START
#		SMODE SET TO +0

		BANK	25
		SETLOC	SELFCHEC
		BANK

		COUNT*	$$/SELF

S+ZERO		EQUALS	ZERO

SIDLOOP		CA	S+ZERO
		TS	SMODE
		TC	SELFCHK		# GO TO IDLE LOOP

## Page 1287
SMODECHK	EXTEND
		QXCH	SKEEP1
		TC	CHECKNJ		# CHECK FOR NEW JOB
		CCS	SMODE
		TC	SIDLOOP		# MOONSHOT: NO SELF-CHECK OPTIONS.
		TC	SMODECHK +2	# TO BACKUP IDLE LOOP
		TC	SIDLOOP		# MOONSHOT: NO SELF-CHECK OPTIONS.
		TC	SIDLOOP		# MOONSHOT: NO SELF-CHECK OPTIONS.

CHECKNJ		EXTEND
		QXCH	SELFRET		# SAVE RETURN ADDRESS WHILE TESTING NEWJOB
		TC	POSTJUMP	# TO SEE IF ANY JOBS HAVE BECOME ACTIVE.
		CADR	ADVAN

SELFCHK		TC	SMODECHK	# ** CHARLEY, COME IN HERE

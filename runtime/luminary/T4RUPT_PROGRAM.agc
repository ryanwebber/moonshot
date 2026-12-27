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

## MOONSHOT: T4RUPT is cut to its clock. Luminary's T4RUPT drove the DSKY relays every 20 or
## 120 MS and ran the RCS, rendezvous radar, IMU and DAP monitors in turn; all of that belongs to
## subsystems the runtime doesn't have yet. What is left keeps T4RUPT running every 120 MS, as
## Luminary's NODSPOUT path did, so a later DSKY or monitor has a place to go.

## Page 155
		BANK	12
		SETLOC	T4RUP
		BANK

		COUNT*	$$/T4RPT
T4RUPT		TS	BANKRUPT

		EXTEND
		QXCH	QRUPT

		CAF	120MRUPT	# SET FOR NEXT CDRIVE
SETTIME4	TS	TIME4

		TCF	RESUME		# MOONSHOT: NOTHING TO DO.

120MRUPT	DEC	16372

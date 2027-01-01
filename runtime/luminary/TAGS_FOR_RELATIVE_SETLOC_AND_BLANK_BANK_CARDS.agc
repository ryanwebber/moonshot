### FILE="Main.annotation"
## Copyright:	Public domain.
## Filename:	TAGS_FOR_RELATIVE_SETLOC.agc
## Purpose:	Part of the source code for Luminary 1A build 099.
##		It is part of the source code for the Lunar Module's (LM)
##		Apollo Guidance Computer (AGC), for Apollo 11.
##
## Assembler:	yaYUL
## Contact:	Jim Lawton <jim.lawton@gmail.com>
## Website:	www.ibiblio.org/apollo.
## Pages:	028-037
## Mod history:	2009-05-16	JVL	Transcribed from page images.
##		2016-12-13 RSB	Proofed text comments with octopus/ProoferComments
##				and corrected the errors found.
##
## This source code has been transcribed or otherwise adapted from digitized
## images of a hardcopy from the MIT Museum.  The digitization was performed
## by Paul Fjeld, and arranged for by Deborah Douglas of the Museum.  Many
## thanks to both.  The images (with suitable reduction in storage size and
## consequent reduction in image quality as well) are available online at
## www.ibiblio.org/apollo.  If for some reason you find that the images are
## illegible, contact me at info@sandroid.org about getting access to the
## (much) higher-quality images which Paul actually created.
##
## Notations on the hardcopy document read, in part:
##
##    Assemble revision 001 of AGC program LMY99 by NASA 2021112-061
##    16:27 JULY 14, 1969
## MOONSHOT: cut to the tags the runtime uses, and repacked. Fixed-fixed (02 and 03) holds
## the interpreter and the runtime code a program calls or an interrupt enters, bank 00 and
## 01 the rest of the interpreter, bank 01 also T4RUPT and the display (Luminary had it in 12),
## and bank 04 the timer list, T3RUPT, the select, the restart path and the DAP idler
## (Luminary had it in 16). Banks 05 to 43 are the program's. See docs/runtime.md.

## Page 28
 		COUNT	BANKSUM

		BLOCK	02
FFTAG4		EQUALS
FFTAG7		EQUALS
		BNKSUM	02

		BLOCK	03
FFTAG6		EQUALS
		BNKSUM	03

		BANK	01
		BNKSUM	01

		BANK	04
T4RUP		EQUALS
DAPS1		EQUALS
		BNKSUM	04

		BANK	30
LOWSUPER	EQUALS			# MOONSHOT: FOR SBANK= AFTER PINBALL (PINBALL.AGC).

		BANK	40
PINBALL1	EQUALS
		BNKSUM	40

		BANK	41
PINBALL2	EQUALS
		BNKSUM	41


		BANK	42
JOBCODE		EQUALS			# MOONSHOT: THE DISPATCH (SCHED.AGC) AND SUPCALL ROUTINES.
		BNKSUM	42

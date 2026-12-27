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
## MOONSHOT: cut to the tags the runtime uses, and repacked. The runtime's switched-bank
## code all goes in bank 04 (Luminary spread it over 10, 06, 13, 14, 16 and 25); bank 00
## keeps DELAYJOB, which must stay there, and bank 01 keeps the Executive, the Waitlist
## and the restart routine beside the program's restart tables. Banks 05 to 43 are the
## program's. See docs/runtime.md.

## Page 28
 		COUNT	BANKSUM

		BLOCK	02
FFTAG1		EQUALS
FFTAG2		EQUALS
FFTAG4		EQUALS
FFTAG7		EQUALS
		BNKSUM	02

		BLOCK	03
FFTAG5		EQUALS
FFTAG6		EQUALS
		BNKSUM	03

		BANK	00
DLAYJOB		EQUALS
		BNKSUM	00

		BANK	01
RESTART		EQUALS
		BNKSUM	01

		BANK	04
FRANDRES	EQUALS
T4RUP		EQUALS
DISPLAYS	EQUALS
PHASETAB	EQUALS
SELFCHEC	EQUALS
DAPS1		EQUALS
		BNKSUM	04

DELAYNUM	EQUALS	TWO

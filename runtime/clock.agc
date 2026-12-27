# Copyright:	Public domain.
# Filename:	clock.agc
# Purpose:	$clock::now (interface.moon): the mission clock, TIME2 and TIME1, as
#		a double-precision count of centiseconds. A counter increment happens
#		only between instructions, so one DCA reads the pair whole, and
#		CLOCKNOW needs no INHINT.
#
#		CALLING SEQUENCE
#			TC	CLOCKNOW
#			...			(RETURNS HERE, TIME2 IN A, TIME1 IN L)

		BLOCK	02
		SETLOC	FFTAG4
		BANK

		COUNT*	$$/CLOCK

CLOCKNOW	EXTEND
		DCA	TIME2
		TC	Q

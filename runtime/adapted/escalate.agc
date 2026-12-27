# Copyright:	Public domain.
# Filename:	escalate.agc
# Purpose:	Adaptation 3: a restart loop escalates to an abort (semantics.md
#		10.3). Luminary restarts a group from its phase however often it
#		fails, so a deterministic bug (a crash that comes back at the same
#		phase) restarts the computer for ever.
#
#		The runtime counts each group's restarts since its job's last
#		commit, in RSTCNT1-6. The restart path counts one each time it
#		restarts the group (ESCALATE, at the top of RESTARTS), and COMMIT
#		zeroes the group's count, since a commit by a running job is
#		progress. A commit the restart path redoes (REDOCMTS) is not: it
#		leaves the count alone, so a crash right after the redo still
#		counts. On the restart after RSTLIMIT restarts with no commit in
#		between, ESCALATE aborts: POODOO, which runs the program's PROGSAFE
#		and ends every group, with alarm 1110. So Apollo 11's 1202s, a
#		restart after every few commits, never escalate. A fresh start zeroes
#		the counts (CLRCMTS).
#
#		RSTLIMIT is the program's: an EQUALS for N, 3 unless the program
#		says otherwise.

		BANK	01
		SETLOC	RESTART
		BANK

		COUNT*	$$/RSROU

# CALLED UNDER INHINT FROM RESTARTS, WITH THE GROUP NUMBER -1 IN MPAC +5. RETURNS IF THE GROUP MAY
# RESTART.

ESCALATE	INDEX	MPAC +5
		INCR	RSTCNT1
		CS	RSTLIM
		INDEX	MPAC +5
		AD	RSTCNT1		# COUNT - N.
		EXTEND
		BZMF	+2		# NO MORE THAN N RESTARTS: GO ON.
		TCF	+2
		TC	Q
		TC	POODOO		# A RESTART LOOP.
		OCT	01110

RSTLIM		GENADR	RSTLIMIT

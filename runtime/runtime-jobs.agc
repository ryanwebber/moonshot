# Copyright:	Public domain.
# Filename:	runtime-jobs.agc
# Purpose:	The Moonshot runtime under the scheduler (docs/runtime.md, the
#		scheduler): runtime.agc with sched/ in place of Luminary's Executive,
#		Waitlist, restart tables and restart path. A program includes this
#		file first, from a directory that has runtime/ in it, then supplies
#		the tables and routines docs/runtime.md lists: JOBTAB, TASKTAB, the
#		resume tables, the per-job words, slots and entries, PROGINIT,
#		PROGSAFE and EXIT.

$runtime/luminary/TAGS_FOR_RELATIVE_SETLOC_AND_BLANK_BANK_CARDS.agc
$runtime/erasable.agc
$runtime/luminary/INTERRUPT_LEAD_INS.agc
$runtime/luminary/T4RUPT_PROGRAM.agc
$runtime/luminary/INTER-BANK_COMMUNICATION.agc
$runtime/luminary/FIXED-FIXED_CONSTANT_POOL.agc
$runtime/luminary/ALARM_AND_ABORT.agc
$runtime/luminary/DAPIDLER_PROGRAM.agc
$runtime/constants.agc
$runtime/stubs.agc
$runtime/adapted/t5disp.agc
$runtime/adapted/latch.agc
$runtime/clock.agc
$runtime/check.agc
$runtime/abort.agc
$runtime/sched/sched.agc
$runtime/sched/timers.agc
$runtime/sched/save.agc
$runtime/sched/restart.agc

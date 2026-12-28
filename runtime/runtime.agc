# Copyright:	Public domain.
# Filename:	runtime.agc
# Purpose:	The Moonshot runtime: Luminary099's Executive, Waitlist, restart
#		path, alarms and timer interrupts, cut down from the flown source
#		in luminary/ and adapted where docs/runtime.md says. A program
#		includes this file first, from a directory that has runtime/ in it,
#		then supplies what docs/runtime.md lists: PROGSTRT, PROGSAFE and
#		its restart tables.

$runtime/luminary/TAGS_FOR_RELATIVE_SETLOC_AND_BLANK_BANK_CARDS.agc
$runtime/erasable.agc
$runtime/luminary/INTERRUPT_LEAD_INS.agc
$runtime/luminary/T4RUPT_PROGRAM.agc
$runtime/luminary/FRESH_START_AND_RESTART.agc
$runtime/luminary/RESTART_TABLES.agc
$runtime/luminary/INTER-BANK_COMMUNICATION.agc
$runtime/luminary/FIXED-FIXED_CONSTANT_POOL.agc
$runtime/luminary/EXECUTIVE.agc
$runtime/luminary/WAITLIST.agc
$runtime/luminary/AGC_BLOCK_TWO_SELF-CHECK.agc
$runtime/luminary/PHASE_TABLE_MAINTENANCE.agc
$runtime/luminary/RESTARTS_ROUTINE.agc
$runtime/luminary/SERVICE_ROUTINES.agc
$runtime/luminary/ALARM_AND_ABORT.agc
$runtime/luminary/DAPIDLER_PROGRAM.agc
$runtime/constants.agc
$runtime/stubs.agc
$runtime/adapted/phschngx.agc
$runtime/adapted/save.agc
$runtime/adapted/escalate.agc
$runtime/adapted/t5disp.agc
$runtime/adapted/latch.agc
$runtime/clock.agc
$runtime/check.agc
$runtime/abort.agc

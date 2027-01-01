# Copyright:	Public domain.
# Filename:	runtime.agc
# Purpose:	The Moonshot runtime (docs/runtime.md): Luminary099's interrupts,
#		alarms and bank calls, cut down from the flown source in luminary/,
#		with the scheduler in sched/. A program includes this file first,
#		from a directory that has runtime/ in it, then supplies the tables
#		and routines docs/runtime.md lists: JOBTAB, TASKTAB, the program
#		tables, the resume tables, the per-job words, slots and entries,
#		PROGINIT and EXIT.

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
$runtime/supcall.agc
$runtime/pinball/pinball.agc
$runtime/adapted/t5disp.agc
$runtime/adapted/latch.agc
$runtime/hardware.agc
$runtime/downlink.agc
$runtime/clock.agc
$runtime/check.agc
$runtime/abort.agc
$runtime/sched/sched.agc
$runtime/sched/timers.agc
$runtime/sched/select.agc
$runtime/sched/save.agc
$runtime/sched/restart.agc
$runtime/luminary/INTERPRETER.agc

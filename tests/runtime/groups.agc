# The restart path resumes every group. SETUP puts each of the six restart groups in a phase, by
# each of PHASCHNG's forms, and a test forces a GOJAM at READY. The restart starts each group's
# job or task, which counts itself:
#	1	a job by its 2CADR, from a variable phase (type C)
#	2	a task by its 2CADR, 0.2 s after TBASE2 (type C)
#	3	a job from the table, 3.3SPOT (type A)
#	4	a job and a task from the table, 4.2SPOT (type A)
#	5	a task from the table, at once, 5.3SPOT (type A)
#	6	a job at the location after the PHASCHNG (type C): SETUP itself, from R6JOB on
# BOOTS counts fresh starts, so it shows that the restart didn't fall back to one.

$runtime/runtime.agc

RSTLIMIT	EQUALS	3
CHKPOL		EQUALS	0

		SETLOC	END-UE
BOOTS		ERASE
R1		ERASE
R2		ERASE
R3		ERASE
R4		ERASE
R4T		ERASE
R5		ERASE
R6		ERASE

		BANK	05
		COUNT*	$$/TEST

PROGSTRT	INCR	BOOTS
		CAF	PRIO20
		TC	NOVAC
		EBANK=	LST1
		2CADR	SETUP
		TCF	SWRETURN

PROGSAFE	TC	Q

SETUP		TC	PHASCHNG
		OCT	07021
		OCT	20000
		2CADR	R1JOB

		TC	PHASCHNG
		OCT	47012
		DEC	20
		2CADR	R2TASK

		TC	PHASCHNG
		OCT	00033

		TC	PHASCHNG
		OCT	40024

		TC	PHASCHNG
		OCT	40035

		TC	PHASCHNG
		OCT	05026
		OCT	20000
R6JOB		INCR	R6
READY		TC	ENDOFJOB

R1JOB		INCR	R1
		TC	ENDOFJOB
R2TASK		INCR	R2
		TC	TASKOVER
R3JOB		INCR	R3
		TC	ENDOFJOB
R4JOB		INCR	R4
		TC	ENDOFJOB
R4TASK		INCR	R4T
		TC	TASKOVER
R5TASK		INCR	R5
		TC	TASKOVER

# Never reached: the test runs for a fixed time. The harness stops here.
EXIT		CA	NEWJOB
		TCF	EXIT

		BANK	01
		SETLOC	RESTART
		BANK

SIZETAB		TC	NOSPOT -12006
		TC	NOSPOT -12004
		TC	NOSPOT -12006
		TC	NOSPOT -12004
		TC	NOSPOT -12006
		TC	3.3SPOT -12004
		TC	4.2SPOT -12006
		TC	NOSPOT -12004
		TC	NOSPOT -12006
		TC	5.3SPOT -12004
		TC	NOSPOT -12006
		TC	NOSPOT -12004

3.3SPOT		OCT	20000
		2CADR	R3JOB

4.2SPOT		OCT	20000
		2CADR	R4JOB
		DEC	10
		-2CADR	R4TASK

5.3SPOT		OCT	77777
		-2CADR	R5TASK

NOSPOT		EQUALS

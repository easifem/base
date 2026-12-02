!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Alarm

PROGRAM main
USE ISO_C_BINDING, ONLY: C_INT
USE SystemInterface, ONLY: System_Alarm
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_INT) :: secs

! Test 1: no alarm was set before
secs = System_Alarm(100_C_INT)
CALL OK(secs .EQ. 0, "System_Alarm: no earlier alarm")

! Test 2: zero cancels the alarm and returns the remaining seconds
secs = System_Alarm(0_C_INT)
CALL OK(secs .GT. 0 .AND. secs .LE. 100, &
        "System_Alarm: remaining seconds")

! Test 3: the alarm is no longer set
secs = System_Alarm(0_C_INT)
CALL OK(secs .EQ. 0, "System_Alarm: cancelled")
END PROGRAM main

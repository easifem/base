!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: TIMESTAMP writes the date and time on the standard output

PROGRAM main
USE Display_Method, ONLY: TIMESTAMP
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: without arguments TIMESTAMP writes the current time on stdout
CALL TIMESTAMP()
CALL OK(.TRUE., "TIMESTAMP runs")

END PROGRAM main

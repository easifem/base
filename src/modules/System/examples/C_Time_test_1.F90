!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Time

PROGRAM main
USE ISO_C_BINDING, ONLY: C_LONG
USE ISO_C_BINDING, ONLY: C_NULL_PTR
USE SystemInterface, ONLY: C_Time
USE SystemInterface, ONLY: System_Time
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_LONG) :: t1, t2

! Test 1: tloc = 0 only returns the time
t1 = C_Time(0_C_LONG)
CALL OK(t1 .GT. 1577836800_C_LONG, "C_Time: after 2020-01-01")

! Test 2: same time as System_Time
t2 = System_Time(C_NULL_PTR)
CALL OK(t2 .GE. t1 .AND. t2 - t1 .LE. 2, "C_Time: same as System_Time")
END PROGRAM main

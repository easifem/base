!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Time

PROGRAM main
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_LONG
USE ISO_C_BINDING, ONLY: C_NULL_PTR
USE SystemInterface, ONLY: System_Time
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_LONG) :: t1
INTEGER(C_LONG), TARGET :: t2

! Test 1: the time is after 2020-01-01 (1577836800 s)
t1 = System_Time(C_NULL_PTR)
CALL OK(t1 .GT. 1577836800_C_LONG, "System_Time: seconds since the epoch")

! Test 2: the time is also written to tloc
t2 = 0
t1 = System_Time(C_LOC(t2))
CALL OK(t1 .EQ. t2, "System_Time: tloc holds the time")
END PROGRAM main

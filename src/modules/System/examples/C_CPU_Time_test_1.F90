!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_CPU_Time

PROGRAM main
USE ISO_C_BINDING, ONLY: C_FLOAT
USE SystemInterface, ONLY: C_CPU_Time
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(C_FLOAT) :: total, user, sys

CALL C_CPU_Time(total, user, sys)

! Test 1: the times are not negative
CALL OK(user .GE. 0.0 .AND. sys .GE. 0.0, "C_CPU_Time: not negative")

! Test 2: the total is the sum of the user time and the system time
CALL OK(ABS(total - user - sys) .LE. 1.0E-5, "C_CPU_Time: total")
END PROGRAM main

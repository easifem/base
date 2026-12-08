!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing TimeStamp

PROGRAM main
USE GlobalData, ONLY: INT64
USE ISO_C_BINDING, ONLY: C_NULL_PTR
USE System_Utility, ONLY: TimeStamp
USE SystemInterface, ONLY: System_Time
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(INT64) :: t1, t2

! Test 1: the time is after 2020-01-01 (1577836800 s)
t1 = TimeStamp()
CALL OK(t1 .GT. 1577836800_INT64, "TimeStamp: seconds since the epoch")

! Test 2: same time as System_Time
t2 = System_Time(C_NULL_PTR)
CALL OK(t2 .GE. t1 .AND. t2 - t1 .LE. 2, "TimeStamp: same as System_Time")
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: The intrinsic SYSTEM_CLOCK works after USE BaseMethod
!
! Regression test for issue #884: SystemInterface exported a function
! named SYSTEM_CLOCK, so this program did not compile.

PROGRAM main
USE BaseMethod
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: t1, t2, rate

! Test 1: the intrinsic subroutine SYSTEM_CLOCK can be called
CALL SYSTEM_CLOCK(count=t1, count_rate=rate)
CALL OK(rate .GE. 0, "SYSTEM_CLOCK: intrinsic is called")

! Test 2: the count does not decrease (when a clock exists)
CALL SYSTEM_CLOCK(count=t2)
CALL OK(rate .EQ. 0 .OR. t2 .GE. t1, "SYSTEM_CLOCK: does not decrease")
END PROGRAM main

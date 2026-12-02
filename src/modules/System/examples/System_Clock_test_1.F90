!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Clock

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ISO_C_BINDING, ONLY: C_LONG
USE SystemInterface, ONLY: System_Clock
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_LONG) :: t1, t2
REAL(DFP) :: s
INTEGER(I4B) :: ii

! Test 1: the processor time is not negative
t1 = System_Clock()
CALL OK(t1 .GE. 0, "System_Clock: not negative")

s = 0.0_DFP
DO ii = 1, 1000000
  s = s + SQRT(REAL(ii, DFP))
END DO

! Test 2: the processor time does not decrease
t2 = System_Clock()
CALL OK(t2 .GE. t1 .AND. s .GT. 0.0_DFP, "System_Clock: does not decrease")
END PROGRAM main

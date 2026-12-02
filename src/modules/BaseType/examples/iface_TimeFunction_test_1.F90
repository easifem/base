!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing iface_TimeFunction
!
! A function of time is called through a procedure pointer.

PROGRAM main
USE BaseType, ONLY: iface_TimeFunction
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
PROCEDURE(iface_TimeFunction), POINTER :: f

f => Ramp

! Test 1: the pointer calls the function
BLOCK
  CALL OK(ABS(f(t=-1.0_DFP)) .LT. tol, "before the ramp")
  CALL OK(ABS(f(t=0.25_DFP) - 0.25_DFP) .LT. tol, "on the ramp")
  CALL OK(ABS(f(t=5.0_DFP) - 1.0_DFP) .LT. tol, "after the ramp")
END BLOCK

CONTAINS

!> Returns t limited to the interval [0, 1]
PURE FUNCTION Ramp(t) RESULT(ans)
  REAL(DFP), INTENT(IN) :: t
  !! time
  REAL(DFP) :: ans
  !! limited value of t
  ans = MIN(MAX(t, 0.0_DFP), 1.0_DFP)
END FUNCTION Ramp

END PROGRAM main

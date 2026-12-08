!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing iface_2DFunction
!
! A function of two real variables is called through a procedure pointer.

PROGRAM main
USE BaseType, ONLY: iface_2DFunction
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
PROCEDURE(iface_2DFunction), POINTER :: f

f => Saddle

! Test 1: the pointer calls the function, and the order of the arguments
! is x, y
BLOCK
  CALL OK(ABS(f(x=3.0_DFP, y=2.0_DFP) - 5.0_DFP) .LT. tol, "by name")
  CALL OK(ABS(f(3.0_DFP, 2.0_DFP) - 5.0_DFP) .LT. tol, "by position")
  CALL OK(ABS(f(2.0_DFP, 3.0_DFP) + 5.0_DFP) .LT. tol, "swapped")
END BLOCK

CONTAINS

!> Returns x**2 - y**2
PURE FUNCTION Saddle(x, y) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x, y
  !! coordinates of the point
  REAL(DFP) :: ans
  !! x**2 - y**2
  ans = x * x - y * y
END FUNCTION Saddle

END PROGRAM main

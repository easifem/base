!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing iface_SpaceFunction
!
! A function of space is called through a procedure pointer.

PROGRAM main
USE BaseType, ONLY: iface_SpaceFunction
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
PROCEDURE(iface_SpaceFunction), POINTER :: f

! Test 1: the pointer calls the function in 1D, 2D and 3D
BLOCK
  f => NormSquare
  CALL OK(ABS(f(x=[3.0_DFP]) - 9.0_DFP) .LT. tol, "1D")
  CALL OK(ABS(f(x=[3.0_DFP, 4.0_DFP]) - 25.0_DFP) .LT. tol, "2D")
  CALL OK(ABS(f(x=[1.0_DFP, 2.0_DFP, 2.0_DFP]) - 9.0_DFP) .LT. tol, "3D")
END BLOCK

! Test 2: the pointer can be set to another function
BLOCK
  f => FirstEntry
  CALL OK(ABS(f(x=[3.0_DFP, 4.0_DFP]) - 3.0_DFP) .LT. tol, &
          "another function")
END BLOCK

CONTAINS

!> Returns the square of the norm of x
PURE FUNCTION NormSquare(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:)
  !! point in space
  REAL(DFP) :: ans
  !! DOT_PRODUCT(x, x)
  ans = DOT_PRODUCT(x, x)
END FUNCTION NormSquare

!> Returns the first entry of x
PURE FUNCTION FirstEntry(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:)
  !! point in space
  REAL(DFP) :: ans
  !! x(1)
  ans = x(1)
END FUNCTION FirstEntry

END PROGRAM main

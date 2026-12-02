!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing iface_VectorFunction
!
! The argument of a vector function is optional. The function allocates
! its result.

PROGRAM main
USE BaseType, ONLY: iface_VectorFunction
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
PROCEDURE(iface_VectorFunction), POINTER :: f

f => TwiceOrDefault

! Test 1: the size of the result follows the argument
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:)
  y = f(x=[1.0_DFP, 2.0_DFP, 3.0_DFP])
  CALL OK(SIZE(y) .EQ. 3, "with x, size")
  CALL OK(ALL(ABS(y - [2.0_DFP, 4.0_DFP, 6.0_DFP]) .LT. tol), &
          "with x, values")
END BLOCK

! Test 2: the function is called without the argument
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:)
  y = f()
  CALL OK(SIZE(y) .EQ. 2, "without x, size")
  CALL OK(ALL(ABS(y - [7.0_DFP, 8.0_DFP]) .LT. tol), &
          "without x, values")
END BLOCK

CONTAINS

!> Returns 2 * x, or [7, 8] if x is absent
PURE FUNCTION TwiceOrDefault(x) RESULT(ans)
  REAL(DFP), INTENT(IN), OPTIONAL :: x(:)
  !! arguments of the function
  REAL(DFP), ALLOCATABLE :: ans(:)
  !! value of the function
  IF (PRESENT(x)) THEN
    ans = 2.0_DFP * x
  ELSE
    ans = [7.0_DFP, 8.0_DFP]
  END IF
END FUNCTION TwiceOrDefault

END PROGRAM main

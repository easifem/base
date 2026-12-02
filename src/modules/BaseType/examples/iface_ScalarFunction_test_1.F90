!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing iface_ScalarFunction
!
! The argument of a scalar function is optional. A constant function is
! called without it.

PROGRAM main
USE BaseType, ONLY: iface_ScalarFunction
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
PROCEDURE(iface_ScalarFunction), POINTER :: f

f => SumOrDefault

! Test 1: the pointer calls the function with the argument
BLOCK
  CALL OK(ABS(f(x=[1.0_DFP, 2.0_DFP]) - 3.0_DFP) .LT. tol, "with x")
END BLOCK

! Test 2: the pointer calls the function without the argument
BLOCK
  CALL OK(ABS(f() - 7.0_DFP) .LT. tol, "without x")
END BLOCK

CONTAINS

!> Returns the sum of x, or 7 if x is absent
PURE FUNCTION SumOrDefault(x) RESULT(ans)
  REAL(DFP), INTENT(IN), OPTIONAL :: x(:)
  !! arguments of the function
  REAL(DFP) :: ans
  !! value of the function
  ans = 7.0_DFP
  IF (PRESENT(x)) ans = SUM(x)
END FUNCTION SumOrDefault

END PROGRAM main

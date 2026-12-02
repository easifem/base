!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing iface_1DFunction
!
! A function of one real variable is passed to a small integration
! routine.

PROGRAM main
USE BaseType, ONLY: iface_1DFunction
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
PROCEDURE(iface_1DFunction), POINTER :: f

f => Cubic

! Test 1: the pointer calls the function
BLOCK
  CALL OK(ABS(f(x=2.0_DFP) - 8.0_DFP) .LT. tol, "x=2")
  CALL OK(ABS(f(x=-2.0_DFP) + 8.0_DFP) .LT. tol, "x=-2")
END BLOCK

! Test 2: the pointer is passed to a procedure. Simpson's rule is exact
! for cubic polynomials.
BLOCK
  CALL OK(ABS(Simpson(f, 0.0_DFP, 2.0_DFP) - 4.0_DFP) .LT. tol, &
          "as an argument")
END BLOCK

CONTAINS

!> Returns the cube of x
PURE FUNCTION Cubic(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  !! point
  REAL(DFP) :: ans
  !! x**3
  ans = x**3
END FUNCTION Cubic

!> Integrates func from a to b with Simpson's rule
FUNCTION Simpson(func, a, b) RESULT(ans)
  PROCEDURE(iface_1DFunction), POINTER, INTENT(IN) :: func
  !! function to integrate
  REAL(DFP), INTENT(IN) :: a
  !! lower limit
  REAL(DFP), INTENT(IN) :: b
  !! upper limit
  REAL(DFP) :: ans
  !! integral of func
  ans = (b - a) / 6.0_DFP * &
        (func(a) + 4.0_DFP * func(0.5_DFP * (a + b)) + func(b))
END FUNCTION Simpson

END PROGRAM main

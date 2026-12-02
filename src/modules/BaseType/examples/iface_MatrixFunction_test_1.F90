!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing iface_MatrixFunction
!
! The argument of a matrix function is optional. The function allocates
! its result.

PROGRAM main
USE BaseType, ONLY: iface_MatrixFunction
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
PROCEDURE(iface_MatrixFunction), POINTER :: f

f => DiagOrDefault

! Test 1: the shape of the result follows the argument
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:, :)
  REAL(DFP) :: want(2, 2)
  want = 0.0_DFP
  want(1, 1) = 3.0_DFP
  want(2, 2) = 4.0_DFP
  y = f(x=[3.0_DFP, 4.0_DFP])
  CALL OK(ALL(SHAPE(y) .EQ. [2, 2]), "with x, shape")
  CALL OK(ALL(ABS(y - want) .LT. tol), "with x, values")
END BLOCK

! Test 2: the function is called without the argument
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:, :)
  y = f()
  CALL OK(ALL(SHAPE(y) .EQ. [1, 3]), "without x, shape")
  CALL OK(ALL(ABS(y - 7.0_DFP) .LT. tol), "without x, values")
END BLOCK

CONTAINS

!> Returns the diagonal matrix of x, or a 1 by 3 matrix if x is absent
PURE FUNCTION DiagOrDefault(x) RESULT(ans)
  REAL(DFP), INTENT(IN), OPTIONAL :: x(:)
  !! arguments of the function
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! value of the function
  INTEGER(I4B) :: ii
  IF (PRESENT(x)) THEN
    ALLOCATE (ans(SIZE(x), SIZE(x)))
    ans = 0.0_DFP
    DO ii = 1, SIZE(x)
      ans(ii, ii) = x(ii)
    END DO
  ELSE
    ALLOCATE (ans(1, 3))
    ans = 7.0_DFP
  END IF
END FUNCTION DiagOrDefault

END PROGRAM main

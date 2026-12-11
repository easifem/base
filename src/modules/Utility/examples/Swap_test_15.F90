!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Swap of a rank-3 array with repeated indices gives a copy

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE SwapUtility, ONLY: Swap
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP) :: b(2, 3, 4)
REAL(DFP), ALLOCATABLE :: a(:, :, :)
INTEGER(I4B) :: i, j, k

! b(i, j, k) = 100*i + 10*j + k
DO k = 1, 4
  DO j = 1, 3
    DO i = 1, 2
      b(i, j, k) = REAL(100 * i + 10 * j + k, DFP)
    END DO
  END DO
END DO

! Test 1: each pair of equal indices gives a copy of b
CALL Swap(a, b, 1, 1, 2)
CALL OK(IsCopy(a), "(1,1,2): a = b")

CALL Swap(a, b, 3, 1, 3)
CALL OK(IsCopy(a), "(3,1,3): a = b")

CALL Swap(a, b, 1, 2, 2)
CALL OK(IsCopy(a), "(1,2,2): a = b")

! Test 2: three equal indices
CALL Swap(a, b, 3, 3, 3)
CALL OK(IsCopy(a), "(3,3,3): a = b")

! Test 3: a permutation still permutes
CALL Swap(a, b, 3, 1, 2)
CALL OK(ALL(SHAPE(a) .EQ. [4, 2, 3]), "(3,1,2): shape")
CALL OK(a(4, 2, 3) .EQ. b(2, 3, 4), "(3,1,2): a(k,i,j) = b(i,j,k)")

CONTAINS

! true if x has the shape and the values of b
FUNCTION IsCopy(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:, :, :)
  LOGICAL(LGT) :: ans

  ans = ALL(SHAPE(x) .EQ. SHAPE(b))
  IF (ans) ans = ALL(x .EQ. b)
END FUNCTION IsCopy

END PROGRAM main

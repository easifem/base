!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Swap of a rank-4 array with wrong indices gives a copy

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE SwapUtility, ONLY: Swap
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP) :: b(2, 3, 4, 5)
REAL(DFP), ALLOCATABLE :: a(:, :, :, :)
INTEGER(I4B) :: i, j, k, l

! b(i, j, k, l) = 1000*i + 100*j + 10*k + l
DO l = 1, 5
  DO k = 1, 4
    DO j = 1, 3
      DO i = 1, 2
        b(i, j, k, l) = REAL(1000 * i + 100 * j + 10 * k + l, DFP)
      END DO
    END DO
  END DO
END DO

! Test 1: repeated indices give a copy of b
CALL Swap(a, b, 1, 1, 2, 3)
CALL OK(IsCopy(a), "(1,1,2,3): a = b")

CALL Swap(a, b, 4, 2, 3, 4)
CALL OK(IsCopy(a), "(4,2,3,4): a = b")

CALL Swap(a, b, 2, 2, 2, 2)
CALL OK(IsCopy(a), "(2,2,2,2): a = b")

! Test 2: a permutation still permutes
CALL Swap(a, b, 4, 1, 2, 3)
CALL OK(ALL(SHAPE(a) .EQ. [5, 2, 3, 4]), "(4,1,2,3): shape")
CALL OK(a(5, 2, 3, 4) .EQ. b(2, 3, 4, 5), &
        "(4,1,2,3): a(l,i,j,k) = b(i,j,k,l)")

! Test 3: an index out of range gives a copy of b
CALL Swap(a, b, 5, 1, 2, 3)
CALL OK(IsCopy(a), "(5,1,2,3): a = b")

CALL Swap(a, b, 1, 2, 3, 0)
CALL OK(IsCopy(a), "(1,2,3,0): a = b")

CONTAINS

! true if x has the shape and the values of b
FUNCTION IsCopy(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:, :, :, :)
  LOGICAL(LGT) :: ans

  ans = ALL(SHAPE(x) .EQ. SHAPE(b))
  IF (ans) ans = ALL(x .EQ. b)
END FUNCTION IsCopy

END PROGRAM main

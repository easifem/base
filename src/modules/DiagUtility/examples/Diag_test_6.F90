!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Diag on rectangular matrices

PROGRAM main
USE DiagUtility, ONLY: Diag
USE DiagUtility, ONLY: DiagIndx
USE DiagUtility, ONLY: DiagSize
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B) :: ii
REAL(DFP) :: a(4, 7), b(7, 4)

a = RESHAPE([(REAL(ii, DFP), ii=1, 28)], SHAPE(a))
b = RESHAPE([(REAL(ii, DFP), ii=1, 28)], SHAPE(b))

! Test 1: more columns than rows, every diagonal
BLOCK
  CALL OK(checkAll(a), "4 x 7: every diagonal")
END BLOCK

! Test 2: more rows than columns, every diagonal
BLOCK
  CALL OK(checkAll(b), "7 x 4: every diagonal")
END BLOCK

! Test 3: some sizes
BLOCK
  CALL OK(SIZE(Diag(a, 4_I4B)) .EQ. 3, "4 x 7: size, diagNo=4")
  CALL OK(SIZE(Diag(b, 0_I4B)) .EQ. 4, "7 x 4: size, diagNo=0")
  CALL OK(SIZE(Diag(a, 8_I4B)) .EQ. 0, "4 x 7: outside the matrix")
END BLOCK

CONTAINS

! Compare Diag with DiagSize and DiagIndx for every diagonal
FUNCTION checkAll(mat) RESULT(ans)
  REAL(DFP), INTENT(IN) :: mat(:, :)
  !! matrix to check
  LOGICAL :: ans
  !! true if every diagonal is right

  INTEGER(I4B) :: m, n, k, jj
  REAL(DFP), ALLOCATABLE :: d(:)
  INTEGER(I4B), ALLOCATABLE :: indx(:, :)

  m = SIZE(mat, 1)
  n = SIZE(mat, 2)
  ans = .TRUE.

  DO k = -m - 1, n + 1
    d = Diag(mat, k)
    indx = DiagIndx(m, n, k)
    IF (SIZE(d) .NE. DiagSize(m, n, k)) THEN
      ans = .FALSE.
      RETURN
    END IF
    DO jj = 1, SIZE(d)
      ans = ans .AND. ABS(d(jj) - mat(indx(jj, 1), indx(jj, 2))) .LT. tol
    END DO
  END DO
END FUNCTION checkAll
END PROGRAM main

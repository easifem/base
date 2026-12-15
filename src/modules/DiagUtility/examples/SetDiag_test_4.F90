!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: SetDiag on rectangular matrices

PROGRAM main
USE DiagUtility, ONLY: SetDiag
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: zero = 0.0_DFP

! Test 1: more columns than rows, every diagonal
BLOCK
  CALL OK(checkAll(4_I4B, 7_I4B), "4 x 7: every diagonal")
END BLOCK

! Test 2: more rows than columns, every diagonal
BLOCK
  CALL OK(checkAll(7_I4B, 4_I4B), "7 x 4: every diagonal")
END BLOCK

CONTAINS

! Set each diagonal with a vector and with one value
FUNCTION checkAll(m, n) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: m
  !! number of rows
  INTEGER(I4B), INTENT(IN) :: n
  !! number of columns
  LOGICAL :: ans
  !! true if every diagonal is right

  INTEGER(I4B) :: k, ii, jj
  REAL(DFP) :: mat(m, n), mat2(m, n), want(m, n), want2(m, n)
  REAL(DFP) :: d(m + n)

  d = [(REAL(ii, DFP), ii=1, m + n)]
  ans = .TRUE.

  DO k = -m - 1, n + 1
    mat = zero
    mat2 = zero
    want = zero
    want2 = zero

    DO jj = 1, n
      DO ii = 1, m
        IF (jj - ii .EQ. k) THEN
          want(ii, jj) = d(MIN(ii, jj))
          want2(ii, jj) = 5.0_DFP
        END IF
      END DO
    END DO

    CALL SetDiag(mat, d, k)
    CALL SetDiag(mat2, [5.0_DFP], k)
    ans = ans .AND. ALL(ABS(mat - want) .LT. tol)
    ans = ans .AND. ALL(ABS(mat2 - want2) .LT. tol)
  END DO
END FUNCTION checkAll
END PROGRAM main

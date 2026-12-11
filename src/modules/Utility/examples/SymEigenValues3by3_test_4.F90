!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing SymEigenValues3by3 for equal, tiny and huge eigenvalues

PROGRAM main
USE EigenUtility, ONLY: SymEigenValues
USE EigenUtility, ONLY: SymEigenValues3by3
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: a multiple of the identity
BLOCK
  REAL(DFP) :: ans(3)
  ans = SymEigenValues3by3(DiagMat(2.0_DFP, 2.0_DFP, 2.0_DFP))
  CALL OK(ALL(ABS(ans - 2.0_DFP) .LE. tol), "2 * I")
  ans = SymEigenValues3by3(DiagMat(0.1_DFP, 0.1_DFP, 0.1_DFP))
  CALL OK(ALL(ABS(ans - 0.1_DFP) .LE. tol), "0.1 * I")
  ans = SymEigenValues(DiagMat(-5.0_DFP, -5.0_DFP, -5.0_DFP))
  CALL OK(ALL(ABS(ans + 5.0_DFP) .LE. tol), "-5 * I, SymEigenValues")
END BLOCK

! Test 2: the zero matrix
BLOCK
  REAL(DFP) :: ans(3)
  ans = SymEigenValues3by3(DiagMat(0.0_DFP, 0.0_DFP, 0.0_DFP))
  CALL OK(ALL(ABS(ans) .LE. 0.0_DFP), "zero matrix")
END BLOCK

! Test 3: tiny and huge entries
BLOCK
  REAL(DFP) :: ans(3), c, expected(3)
  expected = [1.0_DFP, 2.0_DFP, 4.0_DFP]
  c = SQRT(SQRT(TINY(1.0_DFP))) * SQRT(SQRT(SQRT(TINY(1.0_DFP))))
  ans = SymEigenValues3by3(DiagMat(4.0_DFP * c, c, 2.0_DFP * c)) / c
  CALL OK(ALL(ABS(ans - expected) .LE. tol), "tiny entries")
  c = SQRT(SQRT(HUGE(1.0_DFP))) * SQRT(SQRT(SQRT(HUGE(1.0_DFP))))
  ans = SymEigenValues3by3(DiagMat(4.0_DFP * c, c, 2.0_DFP * c)) / c
  CALL OK(ALL(ABS(ans - expected) .LE. tol), "huge entries")
END BLOCK

! Test 4: off-diagonal entries, the eigenvalues are 1, 1 and 4
BLOCK
  REAL(DFP) :: ans(3), mat(3, 3)
  mat = 1.0_DFP
  mat(1, 1) = 2.0_DFP
  mat(2, 2) = 2.0_DFP
  mat(3, 3) = 2.0_DFP
  ans = SymEigenValues3by3(mat)
  CALL OK(ALL(ABS(ans - [1.0_DFP, 1.0_DFP, 4.0_DFP]) .LE. 1.0E-7_DFP), &
          "two equal eigenvalues")
END BLOCK

CONTAINS

PURE FUNCTION DiagMat(a, b, c) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a, b, c
  REAL(DFP) :: ans(3, 3)
  ans = 0.0_DFP
  ans(1, 1) = a
  ans(2, 2) = b
  ans(3, 3) = c
END FUNCTION DiagMat

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: LaplacianEvalAllOrthopol for monomials of degree zero to four

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OrthogonalPolynomialUtility, ONLY: LaplacianEvalAllOrthopol
USE OrthogonalPolynomialUtility, ONLY: LaplacianEvalAllOrthopol_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP) :: x(3)

x = [-0.5_DFP, 0.0_DFP, 2.0_DFP]

! Test 1: all degrees, the points include x = 0
BLOCK
  REAL(DFP) :: ans(3, n + 1)

  ans = LaplacianEvalAllOrthopol(n=n, x=x, orthopol=poly%Monomial)
  CALL OK(ALL(ABS(ans(:, 1:2)) .LT. tol), "degrees 0 and 1")
  CALL OK(ALL(ABS(ans(:, 3) - 2.0_DFP) .LT. tol), "degree 2")
  CALL OK(ALL(ABS(ans(:, 4) - 6.0_DFP * x) .LT. tol), "degree 3")
  CALL OK(ALL(ABS(ans(:, 5) - 12.0_DFP * x**2) .LT. tol), "degree 4")
END BLOCK

! Test 2: low degrees
BLOCK
  REAL(DFP) :: ans0(3, 1), ans1(3, 2)

  ans0 = LaplacianEvalAllOrthopol(n=0_I4B, x=x, orthopol=poly%Monomial)
  CALL OK(ALL(ABS(ans0) .LT. tol), "n = 0")

  ans1 = LaplacianEvalAllOrthopol(n=1_I4B, x=x, orthopol=poly%Monomial)
  CALL OK(ALL(ABS(ans1) .LT. tol), "n = 1")
END BLOCK

! Test 3: the subroutine fills a block of a larger buffer
BLOCK
  REAL(DFP) :: buf(5, 8)
  INTEGER(I4B) :: nrow, ncol

  buf = -99.0_DFP
  CALL LaplacianEvalAllOrthopol_(n=n, x=x, orthopol=poly%Monomial, &
                                 ans=buf, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. n + 1, "subroutine: nrow and ncol")
  CALL OK(ALL(ABS(buf(1:nrow, 5) - 12.0_DFP * x**2) .LT. tol), &
          "subroutine: degree 4")
  CALL OK(ALL(buf(nrow + 1:, :) .EQ. -99.0_DFP) .AND. &
          ALL(buf(:, ncol + 1:) .EQ. -99.0_DFP), &
          "subroutine: the rest of the buffer is unchanged")
END BLOCK

END PROGRAM main

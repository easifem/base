!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: GradientEvalAllOrthopol for all polynomial families

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OrthogonalPolynomialUtility, ONLY: GradientEvalAllOrthopol
USE OrthogonalPolynomialUtility, ONLY: GradientEvalAllOrthopol_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP) :: x(4), zero(4), one(4), ans(4, n + 1)

x = [-1.0_DFP, -0.3_DFP, 0.0_DFP, 0.8_DFP]
zero = 0.0_DFP
one = 1.0_DFP

! Test 1: monomials, the points include x = 0
ans = GradientEvalAllOrthopol(n=n, x=x, orthopol=poly%Monomial)
CALL OK(Same(ans, zero, one, 2.0_DFP * x, 3.0_DFP * x**2), "Monomial")

! Test 2: Legendre
ans = GradientEvalAllOrthopol(n=n, x=x, orthopol=poly%Legendre)
CALL OK(Same(ans, zero, one, 3.0_DFP * x, &
             1.5_DFP * (5.0_DFP * x**2 - 1.0_DFP)), "Legendre")

! Test 3: Chebyshev
ans = GradientEvalAllOrthopol(n=n, x=x, orthopol=poly%Chebyshev)
CALL OK(Same(ans, zero, one, 4.0_DFP * x, 12.0_DFP * x**2 - 3.0_DFP), &
        "Chebyshev")

! Test 4: ultraspherical, lambda = 1
ans = GradientEvalAllOrthopol(n=n, x=x, orthopol=poly%Ultraspherical, &
                              lambda=1.0_DFP)
CALL OK(Same(ans, zero, 2.0_DFP * one, 8.0_DFP * x, &
             24.0_DFP * x**2 - 4.0_DFP), "Ultraspherical")

! Test 5: Jacobi, alpha = 1 and beta = 0
! P3 = (35 x^3 + 15 x^2 - 15 x - 3) / 8
ans = GradientEvalAllOrthopol(n=n, x=x, orthopol=poly%Jacobi, &
                              alpha=1.0_DFP, beta=0.0_DFP)
CALL OK(Same(ans, zero, 1.5_DFP * one, 5.0_DFP * x + 1.0_DFP, &
             (105.0_DFP * x**2 + 30.0_DFP * x - 15.0_DFP) / 8.0_DFP), &
        "Jacobi")

! Test 6: Lobatto
ans = GradientEvalAllOrthopol(n=n, x=x, orthopol=poly%Lobatto)
CALL OK(Same(ans, -0.5_DFP * one, 0.5_DFP * one, &
             SQRT(1.5_DFP) * x, &
             SQRT(2.5_DFP) * 0.5_DFP * (3.0_DFP * x**2 - 1.0_DFP)), &
        "Lobatto")

! Test 7: unscaled Lobatto
ans = GradientEvalAllOrthopol(n=n, x=x, orthopol=poly%UnscaledLobatto)
CALL OK(Same(ans, -0.5_DFP * one, 0.5_DFP * one, x, &
             0.5_DFP * (3.0_DFP * x**2 - 1.0_DFP)), "UnscaledLobatto")

! Test 8: degree zero
BLOCK
  REAL(DFP) :: ans0(4, 1)

  ans0 = GradientEvalAllOrthopol(n=0_I4B, x=x, orthopol=poly%Monomial)
  CALL OK(ALL(ABS(ans0(:, 1)) .LT. tol), "degree zero, Monomial")

  ans0 = GradientEvalAllOrthopol(n=0_I4B, x=x, orthopol=poly%Lobatto)
  CALL OK(ALL(ABS(ans0(:, 1) + 0.5_DFP) .LT. tol), &
          "degree zero, Lobatto")
END BLOCK

! Test 9: the subroutine fills a block of a larger buffer
BLOCK
  REAL(DFP) :: buf(6, 7)
  INTEGER(I4B) :: nrow, ncol

  buf = -99.0_DFP
  CALL GradientEvalAllOrthopol_(n=n, x=x, orthopol=poly%Monomial, &
                                ans=buf, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. n + 1, "subroutine: nrow and ncol")
  CALL OK(Same(buf(1:nrow, 1:ncol), zero, one, 2.0_DFP * x, &
               3.0_DFP * x**2), "subroutine: same values")
  CALL OK(ALL(buf(nrow + 1:, :) .EQ. -99.0_DFP) .AND. &
          ALL(buf(:, ncol + 1:) .EQ. -99.0_DFP), &
          "subroutine: the rest of the buffer is unchanged")
END BLOCK

CONTAINS

! true if the columns of mat are c1, c2, c3 and c4
FUNCTION Same(mat, c1, c2, c3, c4) RESULT(isok)
  REAL(DFP), INTENT(IN) :: mat(:, :)
  REAL(DFP), INTENT(IN) :: c1(:), c2(:), c3(:), c4(:)
  LOGICAL :: isok

  isok = ALL(ABS(mat(:, 1) - c1) .LT. tol) &
         .AND. ALL(ABS(mat(:, 2) - c2) .LT. tol) &
         .AND. ALL(ABS(mat(:, 3) - c3) .LT. tol) &
         .AND. ALL(ABS(mat(:, 4) - c4) .LT. tol)
END FUNCTION Same

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: EvalAllOrthopol for all families except Jacobi

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OrthogonalPolynomialUtility, ONLY: EvalAllOrthopol
USE OrthogonalPolynomialUtility, ONLY: EvalAllOrthopol_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP) :: x(4), ans(4, n + 1)

x = [-1.0_DFP, -0.3_DFP, 0.0_DFP, 0.8_DFP]

! Test 1: monomials
ans = EvalAllOrthopol(n=n, x=x, orthopol=poly%Monomial)
CALL OK(Same(ans, 1.0_DFP + 0.0_DFP * x, x, x**2, x**3), "Monomial")

! Test 2: Legendre
ans = EvalAllOrthopol(n=n, x=x, orthopol=poly%Legendre)
CALL OK(Same(ans, 1.0_DFP + 0.0_DFP * x, x, &
             0.5_DFP * (3.0_DFP * x**2 - 1.0_DFP), &
             0.5_DFP * (5.0_DFP * x**3 - 3.0_DFP * x)), "Legendre")

! Test 3: Chebyshev
ans = EvalAllOrthopol(n=n, x=x, orthopol=poly%Chebyshev)
CALL OK(Same(ans, 1.0_DFP + 0.0_DFP * x, x, 2.0_DFP * x**2 - 1.0_DFP, &
             4.0_DFP * x**3 - 3.0_DFP * x), "Chebyshev")

! Test 4: ultraspherical, lambda = 1 gives Chebyshev of the second kind
ans = EvalAllOrthopol(n=n, x=x, orthopol=poly%Ultraspherical, &
                      lambda=1.0_DFP)
CALL OK(Same(ans, 1.0_DFP + 0.0_DFP * x, 2.0_DFP * x, &
             4.0_DFP * x**2 - 1.0_DFP, &
             8.0_DFP * x**3 - 4.0_DFP * x), "Ultraspherical")

! Test 5: Lobatto
ans = EvalAllOrthopol(n=n, x=x, orthopol=poly%Lobatto)
CALL OK(Same(ans, 0.5_DFP * (1.0_DFP - x), 0.5_DFP * (1.0_DFP + x), &
             1.5_DFP * (x**2 - 1.0_DFP) / SQRT(6.0_DFP), &
             2.5_DFP * (x**3 - x) / SQRT(10.0_DFP)), "Lobatto")

! Test 6: unscaled Lobatto
ans = EvalAllOrthopol(n=n, x=x, orthopol=poly%UnscaledLobatto)
CALL OK(Same(ans, 0.5_DFP * (1.0_DFP - x), 0.5_DFP * (1.0_DFP + x), &
             0.5_DFP * (x**2 - 1.0_DFP), &
             0.5_DFP * (x**3 - x)), "UnscaledLobatto")

! Test 7: degree zero gives one column
BLOCK
  REAL(DFP) :: ans0(4, 1)

  ans0 = EvalAllOrthopol(n=0_I4B, x=x, orthopol=poly%Monomial)
  CALL OK(ALL(ABS(ans0(:, 1) - 1.0_DFP) .LT. tol), "degree zero, Monomial")

  ans0 = EvalAllOrthopol(n=0_I4B, x=x, orthopol=poly%Legendre)
  CALL OK(ALL(ABS(ans0(:, 1) - 1.0_DFP) .LT. tol), "degree zero, Legendre")
END BLOCK

! Test 8: the subroutine fills a block of a larger buffer
BLOCK
  REAL(DFP) :: buf(6, 7)
  INTEGER(I4B) :: nrow, ncol

  buf = -99.0_DFP
  CALL EvalAllOrthopol_(n=n, x=x, orthopol=poly%Chebyshev, ans=buf, &
                        nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. n + 1, "subroutine: nrow and ncol")
  ans = EvalAllOrthopol(n=n, x=x, orthopol=poly%Chebyshev)
  CALL OK(ALL(ABS(buf(1:nrow, 1:ncol) - ans) .LT. tol), &
          "subroutine: same values")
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

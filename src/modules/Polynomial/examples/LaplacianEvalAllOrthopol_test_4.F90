!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: LaplacianEvalAllOrthopol for every polynomial family

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OrthogonalPolynomialUtility, ONLY: LaplacianEvalAllOrthopol
USE OrthogonalPolynomialUtility, ONLY: LaplacianEvalAllOrthopol_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: x(3) = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
REAL(DFP) :: ans(3, n + 1)

! Test 1: Legendre, P2'' = 3 and P3'' = 15x
ans = LaplacianEvalAllOrthopol(n=n, x=x, orthopol=poly%Legendre)
CALL CheckFamily(ans, 3.0_DFP, 15.0_DFP, "Legendre")

! Test 2: Chebyshev, T2'' = 4 and T3'' = 24x
ans = LaplacianEvalAllOrthopol(n=n, x=x, orthopol=poly%Chebyshev)
CALL CheckFamily(ans, 4.0_DFP, 24.0_DFP, "Chebyshev")

! Test 3: Ultraspherical, lambda = 1, C2'' = 8 and C3'' = 48x
ans = LaplacianEvalAllOrthopol(n=n, x=x, orthopol=poly%Ultraspherical, &
                               lambda=1.0_DFP)
CALL CheckFamily(ans, 8.0_DFP, 48.0_DFP, "Ultraspherical")

! Test 4: Jacobi, alpha = beta = 0 is Legendre
ans = LaplacianEvalAllOrthopol(n=n, x=x, orthopol=poly%Jacobi, &
                               alpha=0.0_DFP, beta=0.0_DFP)
CALL CheckFamily(ans, 3.0_DFP, 15.0_DFP, "Jacobi")

! Test 5: Lobatto, L2'' = SQRT(3/2) and L3'' = 3 SQRT(5/2) x
ans = LaplacianEvalAllOrthopol(n=n, x=x, orthopol=poly%Lobatto)
CALL CheckFamily(ans, SQRT(1.5_DFP), 3.0_DFP * SQRT(2.5_DFP), "Lobatto")

! Test 6: UnscaledLobatto, L2'' = 1 and L3'' = 3x
ans = LaplacianEvalAllOrthopol(n=n, x=x, orthopol=poly%UnscaledLobatto)
CALL CheckFamily(ans, 1.0_DFP, 3.0_DFP, "UnscaledLobatto")

! Test 7: subroutine form sets nrow and ncol
BLOCK
  REAL(DFP) :: buf(4, 6)
  INTEGER(I4B) :: nrow, ncol
  buf = -99.0_DFP
  nrow = -1
  ncol = -1
  CALL LaplacianEvalAllOrthopol_(n=n, x=x, orthopol=poly%Legendre, &
                                 ans=buf, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. n + 1, "Legendre: nrow and ncol")
  CALL OK(ALL(buf(4, :) .EQ. -99.0_DFP) .AND. &
          ALL(buf(:, 5:) .EQ. -99.0_DFP), &
          "Legendre: the rest of the buffer is unchanged")
END BLOCK

CONTAINS

! Checks that degrees 0 and 1 vanish, degree 2 is c2 and degree 3 is c3*x
SUBROUTINE CheckFamily(val, c2, c3, msg)
  REAL(DFP), INTENT(IN) :: val(:, :)
  REAL(DFP), INTENT(IN) :: c2, c3
  CHARACTER(*), INTENT(IN) :: msg

  CALL OK(MAXVAL(ABS(val(:, 1:2))) .LT. tol, msg//": degrees 0 and 1")
  CALL OK(MAXVAL(ABS(val(:, 3) - c2)) .LT. tol, msg//": degree 2")
  CALL OK(MAXVAL(ABS(val(:, 4) - c3 * x)) .LT. tol, msg//": degree 3")
END SUBROUTINE CheckFamily

END PROGRAM main

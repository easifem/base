!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: EvalAllOrthopol for the Jacobi family

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OrthogonalPolynomialUtility, ONLY: EvalAllOrthopol
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP) :: x(3), ans(3, 3)

x = [-0.5_DFP, 0.25_DFP, 0.9_DFP]

! Test 1: alpha = beta = 0 gives the Legendre polynomials
ans = EvalAllOrthopol(n=2_I4B, x=x, orthopol=poly%Jacobi, alpha=0.0_DFP, &
                      beta=0.0_DFP)
CALL OK(ALL(ABS(ans(:, 1) - 1.0_DFP) .LT. tol), "alpha = beta: degree 0")
CALL OK(ALL(ABS(ans(:, 2) - x) .LT. tol), "alpha = beta: degree 1")
CALL OK(ALL(ABS(ans(:, 3) - 0.5_DFP * (3.0_DFP * x**2 - 1.0_DFP)) &
            .LT. tol), "alpha = beta: degree 2")

! Test 2: alpha = 1 and beta = 0
! P1 = (3 x + 1) / 2 and P2 = (5 x^2 + 2 x - 1) / 2
ans = EvalAllOrthopol(n=2_I4B, x=x, orthopol=poly%Jacobi, alpha=1.0_DFP, &
                      beta=0.0_DFP)
CALL OK(ALL(ABS(ans(:, 1) - 1.0_DFP) .LT. tol), &
        "alpha = 1, beta = 0: degree 0")
CALL OK(ALL(ABS(ans(:, 2) - 0.5_DFP * (3.0_DFP * x + 1.0_DFP)) &
            .LT. tol), "alpha = 1, beta = 0: degree 1")
CALL OK(ALL(ABS(ans(:, 3) - 0.5_DFP * (5.0_DFP * x**2 + 2.0_DFP * x &
                                       - 1.0_DFP)) .LT. tol), &
        "alpha = 1, beta = 0: degree 2")

END PROGRAM main

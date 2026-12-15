!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Testing JacobiJacobiLobattoMatrix for n = 0 and
! alpha + beta = -1

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiJacobiLobattoMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: n = 0 with alpha = beta = -0.5 (Chebyshev weight)
! The matrix is [[0, 1], [1, 0]], its eigenvalues are -1 and 1.
BLOCK
  REAL(DFP) :: D(2), E(1)
  CALL JacobiJacobiLobattoMatrix(n=0_I4B, alpha=-0.5_DFP, &
                                 beta=-0.5_DFP, D=D, E=E)
  CALL OK(MAXVAL(ABS(D)) .LT. tol, "alpha=beta=-0.5, D")
  CALL OK(ABS(E(1) - 1.0_DFP) .LT. tol, "alpha=beta=-0.5, E")
END BLOCK

! Test 2: n = 0 with alpha = -0.3, beta = -0.7
! D = [-0.4, 0.4], E(1)**2 = 4 (1 + alpha) (1 + beta) = 0.84,
! so the eigenvalues are -1 and 1.
BLOCK
  REAL(DFP) :: D(2), E(1)
  CALL JacobiJacobiLobattoMatrix(n=0_I4B, alpha=-0.3_DFP, &
                                 beta=-0.7_DFP, D=D, E=E)
  CALL OK(ABS(D(1) + 0.4_DFP) .LT. tol, "alpha=-0.3, beta=-0.7, D(1)")
  CALL OK(ABS(D(2) - 0.4_DFP) .LT. tol, "alpha=-0.3, beta=-0.7, D(2)")
  CALL OK(ABS(E(1)**2 - 0.84_DFP) .LT. tol, &
          "alpha=-0.3, beta=-0.7, E(1)")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing JacobiJacobiLobattoMatrix for alpha /= beta and n = 0

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiJacobiLobattoMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: n = 0 with alpha = 1, beta = 0
BLOCK
  REAL(DFP) :: D(2), E(1), alphaCoeff(0:0), betaCoeff(0:0)
  CALL JacobiJacobiLobattoMatrix(n=0_I4B, alpha=1.0_DFP, beta=0.0_DFP, &
                                 D=D, E=E, alphaCoeff=alphaCoeff, &
                                 betaCoeff=betaCoeff)
  CALL OK(ABS(D(1) + 1.0_DFP / 3.0_DFP) .LT. tol, "n=0, D(1)")
  CALL OK(ABS(D(2) - 1.0_DFP / 3.0_DFP) .LT. tol, "n=0, D(2)")
  CALL OK(ABS(E(1)**2 - 8.0_DFP / 9.0_DFP) .LT. tol, "n=0, E(1)")
  CALL OK(ABS(alphaCoeff(0) + 1.0_DFP / 3.0_DFP) .LT. tol, &
          "n=0, alphaCoeff(0)")
  CALL OK(ABS(betaCoeff(0) - 2.0_DFP) .LT. tol, "n=0, betaCoeff(0)")
END BLOCK

! Test 2: n = 1 with alpha = beta = 0 is the matrix of the Simpson rule
BLOCK
  REAL(DFP) :: D(3), E(2)
  CALL JacobiJacobiLobattoMatrix(n=1_I4B, alpha=0.0_DFP, beta=0.0_DFP, &
                                 D=D, E=E)
  CALL OK(MAXVAL(ABS(D)) .LT. tol, "n=1, alpha=beta=0, D")
  CALL OK(MAXVAL(ABS(E**2 - [1.0_DFP, 2.0_DFP] / 3.0_DFP)) .LT. tol, &
          "n=1, alpha=beta=0, E")
END BLOCK

! Test 3: n = 0 with alpha = beta = -0.5, the eigenvalues are -1 and 1
BLOCK
  REAL(DFP) :: D(2), E(1)
  CALL JacobiJacobiLobattoMatrix(n=0_I4B, alpha=-0.5_DFP, &
                                 beta=-0.5_DFP, D=D, E=E)
  CALL OK(MAXVAL(ABS(D)) .LT. tol, "n=0, alpha=beta=-0.5, D")
  CALL OK(ABS(E(1) - 1.0_DFP) .LT. tol, "n=0, alpha=beta=-0.5, E")
END BLOCK

END PROGRAM main

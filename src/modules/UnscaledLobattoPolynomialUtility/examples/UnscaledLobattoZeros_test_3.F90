!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: UnscaledLobattoZeros for n = 1 and n = 0

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoEval
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoZeros
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: n = 1, the zero of (1 + x) / 2 is -1
BLOCK
  REAL(DFP) :: z(1), y(1)
  z = UnscaledLobattoZeros(n=1_I4B)
  y = UnscaledLobattoEval(n=1_I4B, x=z)
  CALL OK(ABS(z(1) + 1.0_DFP) .LT. tol, "n = 1: zero is -1")
  CALL OK(ABS(y(1)) .LT. tol, "n = 1: polynomial is zero at the point")
END BLOCK

! Test 2: n = 0 gives an empty array
BLOCK
  REAL(DFP), ALLOCATABLE :: z(:)
  z = UnscaledLobattoZeros(n=0_I4B)
  CALL OK(SIZE(z) .EQ. 0, "n = 0: empty result")
END BLOCK

END PROGRAM main

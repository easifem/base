!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: LobattoZeros for n = 1 and n = 0

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LobattoPolynomialUtility, ONLY: LobattoEval
USE LobattoPolynomialUtility, ONLY: LobattoZeros
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: n = 1, the zero of (1+x)/2 is -1
BLOCK
  REAL(DFP) :: z(1)
  z = LobattoZeros(n=1_I4B)
  CALL OK(ABS(z(1) + 1.0_DFP) .LT. tol, "n=1: zero is -1")
  CALL OK(ABS(LobattoEval(n=1_I4B, x=z(1))) .LT. tol, &
          "n=1: polynomial is zero at the point")
END BLOCK

! Test 2: n = 0 gives an empty array
BLOCK
  REAL(DFP), ALLOCATABLE :: z(:)
  z = LobattoZeros(n=0_I4B)
  CALL OK(SIZE(z) .EQ. 0, "n=0: empty result")
END BLOCK

END PROGRAM main

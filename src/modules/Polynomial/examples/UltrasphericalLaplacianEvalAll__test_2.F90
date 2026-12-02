!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalLaplacianEvalAll_ against the exact values

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: &
  UltrasphericalLaplacianEvalAll_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: lambda = 1.0_DFP
REAL(DFP), PARAMETER :: marker = -99.0_DFP
REAL(DFP) :: x(3)

x = [-0.5_DFP, 0.1_DFP, 0.7_DFP]

! Test 1: single point, degrees 0 to 3
BLOCK
  REAL(DFP) :: ans(4), expected(4)
  INTEGER(I4B) :: tsize
  expected = [0.0_DFP, 0.0_DFP, 8.0_DFP, 48.0_DFP * x(1)]
  ans = marker
  tsize = -1
  CALL UltrasphericalLaplacianEvalAll_(n=3_I4B, lambda=lambda, x=x(1), &
                                       ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 4, "tsize is n+1")
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "scalar x, n=3")
END BLOCK

! Test 2: many points, degrees 0 to 3
BLOCK
  REAL(DFP) :: ans(3, 4), expected(3, 4)
  INTEGER(I4B) :: nrow, ncol
  expected(:, 1:2) = 0.0_DFP
  expected(:, 3) = 8.0_DFP
  expected(:, 4) = 48.0_DFP * x
  ans = marker
  nrow = -1
  ncol = -1
  CALL UltrasphericalLaplacianEvalAll_(n=3_I4B, lambda=lambda, x=x, &
                                       ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 4, "active sizes")
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "vector x, n=3")
END BLOCK
END PROGRAM main

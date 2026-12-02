!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalEvalAll_ at a single point

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalEvalAll_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: lambda = 1.0_DFP
REAL(DFP), PARAMETER :: x = 0.3_DFP
REAL(DFP), PARAMETER :: marker = -99.0_DFP

! Test 1: degrees 0 to 3, entries after tsize are not touched
BLOCK
  REAL(DFP) :: ans(6), expected(4)
  INTEGER(I4B) :: tsize
  expected = [1.0_DFP, 2.0_DFP * x, 4.0_DFP * x**2 - 1.0_DFP, &
              8.0_DFP * x**3 - 4.0_DFP * x]
  ans = marker
  CALL UltrasphericalEvalAll_(n=3_I4B, lambda=lambda, x=x, ans=ans, &
                              tsize=tsize)
  CALL OK(tsize .EQ. 4, "tsize is n+1")
  CALL OK(MAXVAL(ABS(ans(1:4) - expected)) .LT. tol, "values, n=3")
  CALL OK(ALL(ABS(ans(5:6) - marker) .LT. tol), &
          "entries after tsize are unchanged")
END BLOCK

! Test 2: n=0
BLOCK
  REAL(DFP) :: ans(1)
  INTEGER(I4B) :: tsize
  CALL UltrasphericalEvalAll_(n=0_I4B, lambda=lambda, x=x, ans=ans, &
                              tsize=tsize)
  CALL OK(tsize .EQ. 1, "tsize is one for n=0")
  CALL OK(ABS(ans(1) - 1.0_DFP) .LT. tol, "value for n=0")
END BLOCK

! Test 3: negative n writes nothing
BLOCK
  REAL(DFP) :: ans(2)
  INTEGER(I4B) :: tsize
  ans = marker
  CALL UltrasphericalEvalAll_(n=-1_I4B, lambda=lambda, x=x, ans=ans, &
                              tsize=tsize)
  CALL OK(tsize .EQ. 0, "tsize is zero for negative n")
  CALL OK(ALL(ABS(ans - marker) .LT. tol), &
          "ans is unchanged for negative n")
END BLOCK
END PROGRAM main

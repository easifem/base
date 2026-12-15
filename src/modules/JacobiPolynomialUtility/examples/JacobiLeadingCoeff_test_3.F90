!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Testing JacobiLeadingCoeff for alpha + beta = -1 and high
! degrees

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiLeadingCoeff
USE JacobiPolynomialUtility, ONLY: JacobiLeadingCoeffRatio
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: n = 0 gives one for alpha + beta = -1
BLOCK
  REAL(DFP) :: ans
  ans = JacobiLeadingCoeff(n=0_I4B, alpha=-0.25_DFP, beta=-0.75_DFP)
  CALL OK(ABS(ans - 1.0_DFP) .LT. tol, "n=0, alpha+beta=-1")
END BLOCK

! Test 2: k_{n+1} / k_n equals JacobiLeadingCoeffRatio, n = 0 to 150
BLOCK
  REAL(DFP) :: k0, k1, ratio, err
  INTEGER(I4B) :: ii
  err = 0.0_DFP
  k0 = JacobiLeadingCoeff(n=0_I4B, alpha=-0.25_DFP, beta=-0.75_DFP)
  DO ii = 0, 149
    k1 = JacobiLeadingCoeff(n=ii + 1, alpha=-0.25_DFP, beta=-0.75_DFP)
    ratio = JacobiLeadingCoeffRatio(n=ii, alpha=-0.25_DFP, &
                                    beta=-0.75_DFP)
    err = MAX(err, ABS(k1 / k0 / ratio - 1.0_DFP))
    k0 = k1
  END DO
  CALL OK(err .LT. tol, "ratio of consecutive degrees, alpha+beta=-1")
END BLOCK

! Test 3: n = 100, alpha = beta = 0, k_n = (2n)! / (2^n (n!)^2)
BLOCK
  REAL(DFP) :: ans, expected
  INTEGER(I4B) :: ii
  ! (2n)! / (2^n (n!)^2) = prod_{i=1}^{n} (n + i) / (2 i)
  expected = 1.0_DFP
  DO ii = 1, 100
    expected = expected * REAL(100 + ii, DFP) / REAL(2 * ii, DFP)
  END DO
  ans = JacobiLeadingCoeff(n=100_I4B, alpha=0.0_DFP, beta=0.0_DFP)
  CALL OK(ABS(ans / expected - 1.0_DFP) .LT. tol, &
          "n=100, alpha=beta=0, relative error")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Clenshaw at one point, with start values, and Chebyshev series

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OrthogonalPolynomialUtility, ONLY: Clenshaw
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: one point, the recurrence of the monic Legendre polynomials
BLOCK
  REAL(DFP) :: x, a(0:2), b(0:2), c(0:2), y

  x = 0.3_DFP
  a = 0.0_DFP
  b = [2.0_DFP, 1.0_DFP / 3.0_DFP, 4.0_DFP / 15.0_DFP]
  c = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  y = Clenshaw(x=x, alpha=a, beta=b, c=c)
  CALL OK(ABS(y - (1.0_DFP + 2.0_DFP * x + 3.0_DFP * (x**2 - 1.0_DFP &
                                         / 3.0_DFP))) .LT. tol, &
          "one point: 1 + 2 x + 3 (x^2 - 1/3)")
END BLOCK

! Test 2: the recurrence coefficients alpha are not zero
! pi0 = 1, pi1 = x - 1, pi2 = (x - 2) pi1 - 3 pi0
BLOCK
  REAL(DFP) :: x, a(0:2), b(0:2), c(0:2), y

  x = 0.5_DFP
  a = [1.0_DFP, 2.0_DFP, 5.0_DFP]
  b = [7.0_DFP, 3.0_DFP, 11.0_DFP]
  c = [1.0_DFP, 2.0_DFP, 4.0_DFP]
  y = Clenshaw(x=x, alpha=a, beta=b, c=c)
  CALL OK(ABS(y - (1.0_DFP + 2.0_DFP * (x - 1.0_DFP) + 4.0_DFP &
                   * ((x - 2.0_DFP) * (x - 1.0_DFP) - 3.0_DFP))) &
          .LT. tol, "one point: alpha is not zero")
END BLOCK

! Test 3: start values y0 and ym1
! pi(-1) = ym1, pi0 = y0, pi1 = (x - alpha0) y0 - beta0 ym1
BLOCK
  REAL(DFP) :: x(2), a(0:1), b(0:1), c(0:1), y(2), s

  x = [-0.4_DFP, 0.7_DFP]
  a = [0.5_DFP, 0.0_DFP]
  b = [2.0_DFP, 1.0_DFP]
  c = [3.0_DFP, 5.0_DFP]
  y = Clenshaw(x=x, alpha=a, beta=b, y0=2.0_DFP, ym1=1.0_DFP, c=c)
  CALL OK(ALL(ABS(y - (6.0_DFP + 5.0_DFP * ((x - 0.5_DFP) * 2.0_DFP &
                                           - 2.0_DFP))) .LT. tol), &
          "vector: y0 = 2 and ym1 = 1")

  s = Clenshaw(x=x(1), alpha=a, beta=b, y0=2.0_DFP, ym1=1.0_DFP, c=c)
  CALL OK(ABS(s - y(1)) .LT. tol, "one point and vector agree")
END BLOCK

! Test 4: degree zero
BLOCK
  REAL(DFP) :: a(0:0), b(0:0), c(0:0), y

  a = 1.0_DFP
  b = 1.0_DFP
  c = 4.0_DFP
  y = Clenshaw(x=0.2_DFP, alpha=a, beta=b, c=c)
  CALL OK(ABS(y - 4.0_DFP) .LT. tol, "degree zero: c0")

  y = Clenshaw(x=0.2_DFP, c=c)
  CALL OK(ABS(y - 2.0_DFP) .LT. tol, "Chebyshev, degree zero: c0 / 2")
END BLOCK

! Test 5: without recurrence coefficients, a Chebyshev series
BLOCK
  INTEGER(I4B) :: ii
  REAL(DFP) :: x(3), c(0:5), y(3), s(3), exact(3)

  x = [-0.8_DFP, 0.1_DFP, 0.6_DFP]
  c = [2.0_DFP, -1.0_DFP, 0.5_DFP, 3.0_DFP, -2.0_DFP, 1.5_DFP]

  exact = 0.5_DFP * c(0)
  DO ii = 1, 5
    exact = exact + c(ii) * COS(REAL(ii, KIND=DFP) * ACOS(x))
  END DO

  y = Clenshaw(x=x, c=c)
  CALL OK(ALL(ABS(y - exact) .LT. tol), "Chebyshev, vector")

  DO ii = 1, 3
    s(ii) = Clenshaw(x=x(ii), c=c)
  END DO
  CALL OK(ALL(ABS(s - exact) .LT. tol), "Chebyshev, one point")
END BLOCK

END PROGRAM main

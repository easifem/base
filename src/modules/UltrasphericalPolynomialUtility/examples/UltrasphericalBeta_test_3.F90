!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: UltrasphericalBeta for n = 0 at lambda = 0 and large lambda

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalBeta
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: piVal

piVal = 4.0_DFP * ATAN(1.0_DFP)

! Test 1: lambda = 0 (Chebyshev weight), integral of the weight is pi
BLOCK
  REAL(DFP) :: b0

  b0 = UltrasphericalBeta(n=0_I4B, lambda=0.0_DFP)
  CALL OK(ABS(b0 - piVal) .LT. tol, "lambda = 0: beta_0 = pi")
END BLOCK

! Test 2: lambda = 0.5 (Legendre) gives 2, lambda = 1 gives pi / 2
BLOCK
  REAL(DFP) :: b0

  b0 = UltrasphericalBeta(n=0_I4B, lambda=0.5_DFP)
  CALL OK(ABS(b0 - 2.0_DFP) .LT. tol, "lambda = 0.5: beta_0 = 2")

  b0 = UltrasphericalBeta(n=0_I4B, lambda=1.0_DFP)
  CALL OK(ABS(b0 - 0.5_DFP * piVal) .LT. tol, "lambda = 1: beta_0 = pi/2")
END BLOCK

! Test 3: large lambda gives a finite value; check the ratio
! beta_0(lambda + 1) / beta_0(lambda) = (lambda + 1/2) / (lambda + 1)
BLOCK
  REAL(DFP) :: b1, b2, lambda

  lambda = 200.0_DFP
  b1 = UltrasphericalBeta(n=0_I4B, lambda=lambda)
  b2 = UltrasphericalBeta(n=0_I4B, lambda=lambda + 1.0_DFP)

  CALL OK(b1 .GT. 0.0_DFP .AND. b1 .LT. HUGE(b1), &
          "lambda = 200: beta_0 is finite")
  CALL OK(ABS(b2 / b1 - (lambda + 0.5_DFP) / (lambda + 1.0_DFP)) &
          .LT. 1.0E-10_DFP, "lambda = 200: ratio of beta_0")
END BLOCK

! Test 4: n >= 1 at lambda = 0 (monic Chebyshev)
BLOCK
  CALL OK(ABS(UltrasphericalBeta(n=1_I4B, lambda=0.0_DFP) - 0.5_DFP) &
          .LT. tol, "lambda = 0: beta_1 = 1/2")
  CALL OK(ABS(UltrasphericalBeta(n=3_I4B, lambda=0.0_DFP) - 0.25_DFP) &
          .LT. tol, "lambda = 0: beta_3 = 1/4")
END BLOCK

END PROGRAM main

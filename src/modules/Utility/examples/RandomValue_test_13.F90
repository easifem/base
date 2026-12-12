!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: RandomValue with a normal distribution and any case of the name

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RandomUtility, ONLY: RandomValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 10000
REAL(DFP) :: x(n), mu, var
INTEGER(I4B) :: ii

! Test 1: Normal has mean 0 and variance 1
BLOCK
  DO ii = 1, n
    x(ii) = RandomValue(distribution="Normal")
  END DO
  mu = SUM(x) / n
  var = SUM((x - mu)**2) / (n - 1)
  CALL OK(ABS(mu) .LT. 0.1_DFP, "Normal: mean is close to 0")
  CALL OK(ABS(var - 1.0_DFP) .LT. 0.1_DFP, "Normal: variance is close to 1")
END BLOCK

! Test 2: the case of the name does not matter. Only the uniform
! distribution has no negative values.
BLOCK
  DO ii = 1, n
    x(ii) = RandomValue(distribution="NORMAL")
  END DO
  CALL OK(ANY(x .LT. 0.0_DFP), "NORMAL gives negative values")

  DO ii = 1, n
    x(ii) = RandomValue(distribution="normal")
  END DO
  CALL OK(ANY(x .LT. 0.0_DFP), "normal gives negative values")

  DO ii = 1, n
    x(ii) = RandomValue(distribution="BINOMIAL")
  END DO
  CALL OK(ANY(x .LT. 0.0_DFP), "BINOMIAL gives negative values")

  DO ii = 1, n
    x(ii) = RandomValue(distribution="UNIFORM")
  END DO
  CALL OK(ALL(x .GE. 0.0_DFP .AND. x .LT. 1.0_DFP), "UNIFORM is in [0, 1)")
END BLOCK

! Test 3: an unknown name prints an error and gives a uniform value
BLOCK
  x(1) = RandomValue(distribution="Nrmal")
  CALL OK(x(1) .GE. 0.0_DFP .AND. x(1) .LT. 1.0_DFP, "unknown name")
END BLOCK

END PROGRAM main

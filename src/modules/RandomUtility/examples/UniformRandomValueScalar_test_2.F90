!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: UniformRandomValueScalar with small and consecutive seeds

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RandomUtility, ONLY: UniformRandomValueScalar
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 1000
REAL(DFP) :: u(n), mu
INTEGER(I4B) :: ii

DO ii = 1, n
  u(ii) = UniformRandomValueScalar(seed=ii)
END DO

! Test 1: the values of the seeds 1 to n are spread over (0, 1)
BLOCK
  mu = SUM(u) / n
  CALL OK(ABS(mu - 0.5_DFP) .LT. 0.05_DFP, "mean over the seeds")
  CALL OK(COUNT(u .LT. 0.1_DFP) .GT. 50, "low values occur")
  CALL OK(COUNT(u .LT. 0.1_DFP) .LT. 150, "low values are not common")
END BLOCK

! Test 2: consecutive seeds give very different values
BLOCK
  CALL OK(MINVAL(ABS(u(2:n) - u(1:n - 1))) .GT. 0.1_DFP, &
          "consecutive seeds")
END BLOCK

END PROGRAM main

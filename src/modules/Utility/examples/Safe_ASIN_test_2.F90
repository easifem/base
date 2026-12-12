!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Safe_ASIN returns NaN for NaN, and clamps infinity

PROGRAM main
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_NAN
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_POSITIVE_INF
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_QUIET_NAN
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_VALUE
USE GlobalData, ONLY: DFP
USE MiscUtility, ONLY: Safe_ASIN
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: nan, inf, pi

nan = IEEE_VALUE(nan, IEEE_QUIET_NAN)
inf = IEEE_VALUE(inf, IEEE_POSITIVE_INF)
pi = ACOS(-1.0_DFP)

! Test 1: NaN is not clamped
CALL OK(IEEE_IS_NAN(Safe_ASIN(nan)), "NaN gives NaN")

! Test 2: infinity is clamped
CALL OK(ABS(Safe_ASIN(inf) - 0.5_DFP * pi) .LT. tol, &
        "+infinity gives pi/2")
CALL OK(ABS(Safe_ASIN(-inf) + 0.5_DFP * pi) .LT. tol, &
        "-infinity gives -pi/2")
END PROGRAM main

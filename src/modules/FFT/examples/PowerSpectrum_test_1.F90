!> author: Shion Shimizu
! date: 2026-12-23
! summary: Testing PowerSpectrum with a sum of a sine and a cosine

PROGRAM main
USE BaseType, ONLY: fftOpt => TypeFFTOpt
USE FFT_Method, ONLY: PowerSpectrum
USE FFT_Method, ONLY: RFFT
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 32
REAL(DFP) :: x(n), p(n / 2 + 1), exact(n / 2 + 1)
INTEGER(I4B) :: j

! x has a sine of amplitude 3 at frequency 2, and a cosine of
! amplitude 1.5 at frequency 5
DO j = 0, n - 1
  x(j + 1) = 3.0_DFP * SIN(2.0_DFP * Pi * 2 * j / n) + &
             1.5_DFP * COS(2.0_DFP * Pi * 5 * j / n)
END DO

! Test 1: with scale forward, an amplitude a gives a**2 / 4
BLOCK
  exact = 0.0_DFP
  exact(3) = 9.0_DFP / 4.0_DFP
  exact(6) = 2.25_DFP / 4.0_DFP
  p = PowerSpectrum(x, scale=fftOpt%forward)
  CALL OK(SIZE(p) .EQ. n / 2 + 1, "size of PowerSpectrum is n/2 + 1")
  CALL OK(IsClose(p, exact), "PowerSpectrum with scale forward")
END BLOCK

! Test 2: the default is the squared magnitude of RFFT
BLOCK
  p = PowerSpectrum(x)
  CALL OK(IsClose(p, ABS(RFFT(x))**2), &
          "PowerSpectrum is ABS(RFFT(x))**2")
END BLOCK

CONTAINS

! True if a and b agree to a tolerance relative to the size of b.
FUNCTION IsClose(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:), b(:)
  LOGICAL(LGT) :: ans

  ans = SIZE(a) .EQ. SIZE(b)
  IF (ans) ans = MAXVAL(ABS(a - b)) .LE. 1.0E+3_DFP * EPSILON(1.0_DFP) * &
                 MAX(1.0_DFP, MAXVAL(ABS(b)))
END FUNCTION IsClose

END PROGRAM main

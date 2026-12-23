!> author: Shion Shimizu
! date: 2026-12-23
! summary: Testing FFTFreq and RFFTFreq

PROGRAM main
USE FFT_Method, ONLY: FFTFreq
USE FFT_Method, ONLY: RFFTFreq
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: FFTFreq for even and odd n
BLOCK
  CALL OK(IsClose(FFTFreq(8), &
                  [0.0_DFP, 1.0_DFP, 2.0_DFP, 3.0_DFP, -4.0_DFP, &
                   -3.0_DFP, -2.0_DFP, -1.0_DFP] / 8.0_DFP), &
          "FFTFreq with n = 8")

  CALL OK(IsClose(FFTFreq(5), &
                  [0.0_DFP, 1.0_DFP, 2.0_DFP, -2.0_DFP, -1.0_DFP] &
                  / 5.0_DFP), &
          "FFTFreq with n = 5")

  CALL OK(IsClose(FFTFreq(1), [0.0_DFP]), "FFTFreq with n = 1")
END BLOCK

! Test 2: FFTFreq with a sample distance
BLOCK
  CALL OK(IsClose(FFTFreq(4, d=0.1_DFP), &
                  [0.0_DFP, 1.0_DFP, -2.0_DFP, -1.0_DFP] / 0.4_DFP), &
          "FFTFreq with n = 4 and d = 0.1")
END BLOCK

! Test 3: RFFTFreq for even and odd n
BLOCK
  CALL OK(SIZE(RFFTFreq(8)) .EQ. 5, "size of RFFTFreq with n = 8")
  CALL OK(IsClose(RFFTFreq(8), &
                  [0.0_DFP, 1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP] &
                  / 8.0_DFP), &
          "RFFTFreq with n = 8")

  CALL OK(IsClose(RFFTFreq(7, d=0.5_DFP), &
                  [0.0_DFP, 1.0_DFP, 2.0_DFP, 3.0_DFP] / 3.5_DFP), &
          "RFFTFreq with n = 7 and d = 0.5")
END BLOCK

CONTAINS

! True if a and b agree to a few units of round off.
FUNCTION IsClose(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:), b(:)
  LOGICAL(LGT) :: ans

  ans = SIZE(a) .EQ. SIZE(b)
  IF (ans) ans = MAXVAL(ABS(a - b)) .LE. 1.0E+2_DFP * EPSILON(1.0_DFP) * &
                 MAX(1.0_DFP, MAXVAL(ABS(b)))
END FUNCTION IsClose

END PROGRAM main

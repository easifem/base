!> author: Shion Shimizu
! date: 2026-12-23
! summary: Remove noise from a signal with a low-pass filter
!
! A slow wave of 3 Hz is spoiled by noise of high frequency. The noise
! here is a sum of fast waves, so the result is the same on every
! computer:
!
!   clean(t) = sin(2 pi 3 t)
!   noisy(t) = clean(t) + 0.3 sin(2 pi 21 t) + 0.2 cos(2 pi 37 t)
!
! A low-pass filter keeps the frequencies below a cutoff and removes
! the others. In the Fourier space, this is one line of code.
!
! 1. RFFT transforms the noisy signal.
! 2. The entries above the cutoff of 10 Hz are set to zero.
! 3. IRFFT transforms back. It needs the number of samples.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE FFT_Method, ONLY: IRFFT
USE FFT_Method, ONLY: RFFT
USE FFT_Method, ONLY: RFFTFreq
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pi
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 128  ! number of samples
REAL(DFP), PARAMETER :: dt = 1.0_DFP / n  ! time between two samples
REAL(DFP), PARAMETER :: cutoff = 10.0_DFP  ! in Hz
REAL(DFP) :: clean(n), noisy(n), filtered(n), freq(n / 2 + 1), t
COMPLEX(DFPC) :: spec(n / 2 + 1)
INTEGER(I4B) :: j

DO j = 1, n
  t = (j - 1) * dt
  clean(j) = SIN(2.0_DFP * Pi * 3.0_DFP * t)
  noisy(j) = clean(j) + 0.3_DFP * SIN(2.0_DFP * Pi * 21.0_DFP * t) + &
             0.2_DFP * COS(2.0_DFP * Pi * 37.0_DFP * t)
END DO

CALL Display("## Step 1: transform the noisy signal")

spec = RFFT(noisy)
freq = RFFTFreq(n, d=dt)

CALL Display("## Step 2: remove the frequencies above the cutoff")

WHERE (freq .GT. cutoff) spec = (0.0_DFP, 0.0_DFP)
CALL Display(val=COUNT(ABS(spec) .GT. 0.0_DFP), &
             msg="entries kept = ")

CALL Display("## Step 3: transform back")

! RFFT has no scaling and IRFFT divides by n, so IRFFT(RFFT(x)) = x.
filtered = IRFFT(spec, n)

CALL Display(val=MAXVAL(ABS(noisy - clean)), &
             msg="largest error of the noisy signal    = ")
CALL Display(val=MAXVAL(ABS(filtered - clean)), &
             msg="largest error of the filtered signal = ")

END PROGRAM main

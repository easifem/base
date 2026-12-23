!> author: Shion Shimizu
! date: 2026-12-23
! summary: Find the frequencies and amplitudes in a sampled signal
!
! A signal is sampled 64 times in one second:
!
!   x(t) = 2 sin(2 pi 5 t) + 0.5 cos(2 pi 12 t)
!
! It has a wave of 5 Hz with amplitude 2, and a wave of 12 Hz with
! amplitude 0.5. The program finds both from the samples alone.
!
! There are three steps:
!
! 1. RFFT transforms the real samples. With scale forward, a wave of
!    amplitude a gives an entry of size a / 2.
! 2. RFFTFreq gives the frequency in Hz of each entry.
! 3. The entries above a threshold are the waves of the signal.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE BaseType, ONLY: fftOpt => TypeFFTOpt
USE Display_Method, ONLY: Display
USE FFT_Method, ONLY: RFFT
USE FFT_Method, ONLY: RFFTFreq
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pi
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 64  ! number of samples
REAL(DFP), PARAMETER :: dt = 1.0_DFP / n  ! time between two samples
REAL(DFP) :: x(n), freq(n / 2 + 1), amp(n / 2 + 1), t
COMPLEX(DFPC) :: spec(n / 2 + 1)
INTEGER(I4B) :: j, k

CALL Display("## Step 1: sample the signal and transform it")

DO j = 1, n
  t = (j - 1) * dt
  x(j) = 2.0_DFP * SIN(2.0_DFP * Pi * 5.0_DFP * t) + &
         0.5_DFP * COS(2.0_DFP * Pi * 12.0_DFP * t)
END DO

! A real signal of n samples has n/2 + 1 independent frequencies.
spec = RFFT(x, scale=fftOpt%forward)
CALL Display(val=SIZE(spec), msg="entries of the half spectrum = ")

CALL Display("## Step 2: the frequency of each entry")

! The samples are dt seconds apart, so the frequencies are in Hz.
freq = RFFTFreq(n, d=dt)
CALL Display(val=freq(1:6), msg="first frequencies in Hz", &
             orient="row", full=.TRUE.)
CALL Display(val=freq(n / 2 + 1), msg="highest frequency in Hz = ")

CALL Display("## Step 3: find the waves")

! An entry of size a/2 belongs to a wave of amplitude a. The entry of
! frequency zero is the mean of the signal, it is not doubled.
amp = 2.0_DFP * ABS(spec)
amp(1) = ABS(spec(1))

DO k = 1, n / 2 + 1
  IF (amp(k) .GT. 0.1_DFP) THEN
    CALL Display(val=freq(k), msg="wave found, frequency in Hz = ")
    CALL Display(val=amp(k), msg="  amplitude = ")
  END IF
END DO

END PROGRAM main

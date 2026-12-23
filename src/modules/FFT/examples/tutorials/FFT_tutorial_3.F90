!> author: Shion Shimizu
! date: 2026-12-23
! summary: Differentiate a periodic function with the FFT
!
! The function u(x) = exp(sin(x)) has the period 2 pi. Its derivative
! is u'(x) = cos(x) exp(sin(x)).
!
! In the Fourier space, the derivative of exp(i k x) is i k exp(i k x).
! So the derivative of a periodic function takes three steps:
!
! 1. RFFT gives the coefficients of u.
! 2. The coefficient of the wave number k is multiplied by i k.
! 3. IRFFT gives u' at the grid points.
!
! The error falls faster than any power of 1/n, because u is smooth.
! The program compares it with a central finite difference, whose
! error falls only as 1/n**2.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE FFT_Method, ONLY: IRFFT
USE FFT_Method, ONLY: RFFT
USE FFT_Method, ONLY: RFFTFreq
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pi
IMPLICIT NONE

INTEGER(I4B) :: i
INTEGER(I4B), PARAMETER :: sizes(4) = [8, 16, 32, 64]

CALL Display("## Error of the derivative for n grid points")

DO i = 1, SIZE(sizes)
  CALL Differentiate(sizes(i))
END DO

CONTAINS

! Computes u' on n points with the FFT and with finite differences.
SUBROUTINE Differentiate(n)
  INTEGER(I4B), INTENT(IN) :: n

  REAL(DFP) :: x(n), u(n), du(n), exact(n), fd(n), h, k(n / 2 + 1)
  COMPLEX(DFPC) :: spec(n / 2 + 1)
  INTEGER(I4B) :: j

  h = 2.0_DFP * Pi / n
  DO j = 1, n
    x(j) = (j - 1) * h
  END DO
  u = EXP(SIN(x))
  exact = COS(x) * u

  ! RFFTFreq gives cycles per unit length. Times 2 pi, it gives the
  ! wave numbers 0, 1, ..., n/2.
  k = 2.0_DFP * Pi * RFFTFreq(n, d=h)

  spec = RFFT(u)
  spec = CMPLX(0.0_DFP, k, KIND=DFPC) * spec

  ! For even n, the last entry is the wave cos(n x / 2). Its derivative
  ! is zero on the grid, so it is set to zero.
  IF (MOD(n, 2) .EQ. 0) spec(n / 2 + 1) = (0.0_DFP, 0.0_DFP)

  du = IRFFT(spec, n)

  ! central finite difference with periodic neighbours
  fd = (CSHIFT(u, 1) - CSHIFT(u, -1)) / (2.0_DFP * h)

  CALL Display("n = "//ToString(n))
  CALL Display(val=MAXVAL(ABS(du - exact)), msg="  FFT error  = ")
  CALL Display(val=MAXVAL(ABS(fd - exact)), msg="  FD error   = ")
END SUBROUTINE Differentiate

END PROGRAM main

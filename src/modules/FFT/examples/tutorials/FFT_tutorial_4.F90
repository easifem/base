!> author: Shion Shimizu
! date: 2026-12-23
! summary: Solve the periodic Poisson equation on a square
!
! The equation is
!
!   -(u_xx + u_yy) = f   on [0, 2 pi) x [0, 2 pi), periodic in x and y
!
! with f = 5 sin(x) cos(2 y). The exact solution is
! u = sin(x) cos(2 y).
!
! The wave exp(i (kx x + ky y)) solves the equation with
! f = (kx**2 + ky**2) exp(i (kx x + ky y)). So each Fourier coefficient
! of u is the coefficient of f divided by kx**2 + ky**2.
!
! 1. RFFT transforms f on the grid. Only the first dimension is
!    halved, so x has wave numbers 0 to n1/2 and y has all of them.
! 2. Each coefficient is divided by kx**2 + ky**2.
! 3. IRFFT transforms back.
!
! The coefficient of kx = ky = 0 is the mean of u. The equation does
! not fix it, so the program sets it to zero. A solution exists only if
! the mean of f is zero.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE FFT_Method, ONLY: FFTFreq
USE FFT_Method, ONLY: IRFFT
USE FFT_Method, ONLY: RFFT
USE FFT_Method, ONLY: RFFTFreq
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pi
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n1 = 32, n2 = 24  ! grid points in x and y
REAL(DFP) :: x(n1), y(n2), f(n1, n2), u(n1, n2), exact(n1, n2)
REAL(DFP) :: kx(n1 / 2 + 1), ky(n2), h1, h2, k2
COMPLEX(DFPC) :: spec(n1 / 2 + 1, n2)
INTEGER(I4B) :: i, j

h1 = 2.0_DFP * Pi / n1
h2 = 2.0_DFP * Pi / n2
x = [((i - 1) * h1, i=1, n1)]
y = [((j - 1) * h2, j=1, n2)]

DO j = 1, n2
  DO i = 1, n1
    f(i, j) = 5.0_DFP * SIN(x(i)) * COS(2.0_DFP * y(j))
    exact(i, j) = SIN(x(i)) * COS(2.0_DFP * y(j))
  END DO
END DO

CALL Display("## Step 1: transform f")

spec = RFFT(f)
CALL Display(val=SHAPE(spec), msg="shape of the half spectrum", &
             orient="row")

CALL Display("## Step 2: divide by kx**2 + ky**2")

! The first dimension has the wave numbers of RFFT, the second those
! of FFT, which include the negative ones.
kx = 2.0_DFP * Pi * RFFTFreq(n1, d=h1)
ky = 2.0_DFP * Pi * FFTFreq(n2, d=h2)

DO j = 1, n2
  DO i = 1, n1 / 2 + 1
    k2 = kx(i)**2 + ky(j)**2
    IF (k2 .GT. 0.0_DFP) THEN
      spec(i, j) = spec(i, j) / k2
    ELSE
      spec(i, j) = (0.0_DFP, 0.0_DFP)
    END IF
  END DO
END DO

CALL Display("## Step 3: transform back and check")

u = IRFFT(spec, n1)
CALL Display(val=MAXVAL(ABS(u - exact)), msg="largest error = ")

END PROGRAM main

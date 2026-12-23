!> author: Shion Shimizu
! date: 2026-12-23
! summary: Solve the 2D heat equation with reusable FFT plans
!
! The heat equation on a periodic square is
!
!   u_t = nu (u_xx + u_yy)   on [0, 2 pi) x [0, 2 pi)
!
! In the Fourier space, each coefficient decays on its own:
!
!   u_k(t + dt) = exp(-nu (kx**2 + ky**2) dt) u_k(t)
!
! So one time step is a forward transform, a product and an inverse
! transform. The same two transforms run at every step. A plan of type
! FFTPlan_ is made once and runs many times.
!
! 1. Initiate makes a plan for RFFT and a plan for IRFFT.
! 2. The time loop calls Execute_ twice per step.
! 3. DEALLOCATE frees the plans.
!
! The initial value u = sin(x) sin(2 y) decays as exp(-5 nu t), which
! gives the exact solution.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE BaseType, ONLY: FFTPlan_
USE BaseType, ONLY: fftOpt => TypeFFTOpt
USE Display_Method, ONLY: Display
USE FFT_Method, ONLY: DEALLOCATE
USE FFT_Method, ONLY: Display
USE FFT_Method, ONLY: Execute_
USE FFT_Method, ONLY: FFTFreq
USE FFT_Method, ONLY: Initiate
USE FFT_Method, ONLY: RFFTFreq
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pi
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 32  ! grid points in each direction
INTEGER(I4B), PARAMETER :: nstep = 200  ! number of time steps
REAL(DFP), PARAMETER :: nu = 0.1_DFP  ! diffusivity
REAL(DFP), PARAMETER :: dt = 0.01_DFP  ! time step
TYPE(FFTPlan_) :: forward, backward
REAL(DFP) :: u(n, n), exact(n, n), decay(n / 2 + 1, n), x(n), h
REAL(DFP) :: kx(n / 2 + 1), ky(n)
COMPLEX(DFPC) :: spec(n / 2 + 1, n)
INTEGER(I4B) :: i, j, step, nrow, ncol

h = 2.0_DFP * Pi / n
x = [((i - 1) * h, i=1, n)]
DO j = 1, n
  DO i = 1, n
    u(i, j) = SIN(x(i)) * SIN(2.0_DFP * x(j))
  END DO
END DO

CALL Display("## Step 1: make the plans")

! The planner measure times several plans and keeps the fastest. This
! takes a moment, which pays off over many steps.
CALL Initiate(forward, dims=[n, n], transform=fftOpt%rfft, &
              planner=fftOpt%measure)
CALL Initiate(backward, dims=[n, n], transform=fftOpt%irfft, &
              planner=fftOpt%measure)
CALL Display(forward, "forward plan:")

! The decay factor of each coefficient does not change in time.
kx = 2.0_DFP * Pi * RFFTFreq(n, d=h)
ky = 2.0_DFP * Pi * FFTFreq(n, d=h)
DO j = 1, n
  DO i = 1, n / 2 + 1
    decay(i, j) = EXP(-nu * (kx(i)**2 + ky(j)**2) * dt)
  END DO
END DO

CALL Display("## Step 2: the time loop")

DO step = 1, nstep
  CALL Execute_(forward, u, spec, nrow, ncol)
  spec = spec * decay
  CALL Execute_(backward, spec, u, nrow, ncol)
END DO

exact = 0.0_DFP
DO j = 1, n
  DO i = 1, n
    exact(i, j) = EXP(-5.0_DFP * nu * nstep * dt) * SIN(x(i)) * &
                  SIN(2.0_DFP * x(j))
  END DO
END DO

CALL Display(val=nstep * dt, msg="final time = ")
CALL Display(val=MAXVAL(ABS(u)), msg="largest value of u = ")
CALL Display(val=MAXVAL(ABS(u - exact)), msg="largest error = ")

CALL Display("## Step 3: free the plans")

CALL DEALLOCATE(forward)
CALL DEALLOCATE(backward)

END PROGRAM main

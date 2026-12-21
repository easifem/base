!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Find complex eigenvalues of a real nonsymmetric matrix
!
! The matrix has 30 rows and is not symmetric:
!
!   A = |  2.0  1.0           |
!       | -0.5  2.0  1.0      |
!       |      -0.5  2.0  1.0 |
!       |            . . .    |
!
! Its eigenvalues are 2 + i sqrt(2) cos(k pi / (n + 1)). They come in
! conjugate pairs. The solver Arnoldi_ stores the real and the imaginary
! parts in two real arrays.
!
! The steps are those of tutorial 1.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE Arnoldi_Method, ONLY: GetEigenPairs
USE Arnoldi_Method, ONLY: Initiate
USE ArnoldiSolve_Method, ONLY: Solve
USE ArnoldiTypes, ONLY: Arnoldi_
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pi
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 30 ! size of the matrix
INTEGER(I4B), PARAMETER :: nev = 3 ! number of wanted eigenvalues
TYPE(Arnoldi_) :: solver
! The solver may return nev + 1 values, so the arrays have one entry more
REAL(DFP) :: dr(nev + 1), di(nev + 1), z(n, nev + 1), yr(n), yi(n)
COMPLEX(DFPC) :: lambda, x(n), y(n)
INTEGER(I4B) :: i, info, nconv

CALL Display("## Step 1: solve")

! "LI" means the largest imaginary part in absolute value. Other choices are
! "SI", "LR" and "SR" (real part), and "LM" and "SM" (magnitude). Here all
! magnitudes are between 2.0 and 2.5, so "LM" would converge slowly.
CALL Initiate(solver, n, nev, which="LI")
CALL Solve(solver, applyA=ApplyA)
CALL GetEigenPairs(solver, dr, di, z, info=info)
CALL Display(val=solver%info, msg="info = ")

! Three eigenvalues would split a pair, so the solver returns four
nconv = solver%numConverged
CALL Display(val=nconv, msg="converged eigenvalues = ")

CALL Display("## Step 2: eigenvalues")

CALL Display(val=dr(1:nconv), msg="real parts", orient="row", full=.TRUE.)
CALL Display(val=di(1:nconv), msg="imaginary parts", orient="row", &
             full=.TRUE.)
CALL Display(val=[(SQRT(2.0_DFP) * COS(i * Pi / (n + 1)), i=1, 2)], &
             msg="exact imaginary parts", orient="row", full=.TRUE.)

CALL Display("## Step 3: eigenvectors")

! A pair takes two columns of z: first the real part of the eigenvector, then
! its imaginary part. The eigenvector of the second value is the conjugate.
! Here all eigenvalues are complex. If di(i) is 0, column i is the
! eigenvector, and the next value is at i + 1.
DO i = 1, nconv, 2
  lambda = CMPLX(dr(i), di(i), DFPC)
  x = CMPLX(z(:, i), z(:, i + 1), DFPC)
  CALL ApplyA(z(:, i), yr)
  CALL ApplyA(z(:, i + 1), yi)
  y = CMPLX(yr, yi, DFPC)
  CALL Display(val=MAXVAL(ABS(y - lambda * x)) .LT. 1.0E-10_DFP, &
               msg="residual of the pair is below 1.0E-10 = ")
END DO

CONTAINS

! y = A x
SUBROUTINE ApplyA(x, y)
  REAL(DFP), CONTIGUOUS, INTENT(IN) :: x(:)
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: y(:)
  y = 2.0_DFP * x
  y(2:n) = y(2:n) - 0.5_DFP * x(1:n - 1)
  y(1:n - 1) = y(1:n - 1) + x(2:n)
END SUBROUTINE ApplyA

END PROGRAM main

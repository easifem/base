!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Find the lowest vibration modes of a bar
!
! A bar of length 1 is fixed at both ends. With linear finite elements of
! length h, its free vibration gives the generalized problem
!
!   K x = lambda M x
!
! where K = tridiag(-1, 2, -1) / h is the stiffness matrix, and
! M = tridiag(1, 4, 1) h / 6 is the mass matrix. The angular frequency is
! the square root of lambda. For the exact bar it is k pi, k = 1, 2, ...
!
! The lowest frequencies are wanted, so the program uses the shift-invert
! mode of tutorial 2. The solver now also needs products with M.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE ArnoldiSolve_Method, ONLY: Solve
USE ArnoldiTypes, ONLY: SymLanczos_
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pi
USE SymLanczos_Method, ONLY: GetEigenPairs
USE SymLanczos_Method, ONLY: Initiate
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: numElem = 100 ! number of elements
INTEGER(I4B), PARAMETER :: n = numElem - 1 ! number of free nodes
INTEGER(I4B), PARAMETER :: nev = 4 ! number of wanted modes
REAL(DFP), PARAMETER :: h = 1.0_DFP / numElem ! length of an element
REAL(DFP), PARAMETER :: sigma = 0.0_DFP ! shift
TYPE(SymLanczos_) :: solver
REAL(DFP) :: lambda(nev), mode(n, nev), gram(nev, nev), y(n)
INTEGER(I4B) :: i, info

CALL Display("## Step 1: solve")

! Mode 3 has a second matrix by default. The shift 0 is allowed, because K is
! not singular. For a free bar K is singular, and the shift must be
! negative.
CALL Initiate(solver, n, nev, which="LM", mode=3_I4B)
CALL Solve(solver, solveOp=SolveShifted, applyB=ApplyM)
CALL GetEigenPairs(solver, lambda, mode, sigma=sigma, info=info)
CALL Display(val=solver%info, msg="info = ")
CALL Display(val=solver%numOp, msg="linear solves = ")

CALL Display("## Step 2: frequencies")

! The finite element values are a little larger than the exact ones
CALL Display(val=SQRT(lambda), msg="frequencies", orient="row", &
             full=.TRUE.)
CALL Display(val=[(i * Pi, i=1, nev)], msg="exact bar", orient="row", &
             full=.TRUE.)

CALL Display("## Step 3: the modes are orthonormal")

! The product of two different modes with M is 0. The product of a mode with
! itself is 1.
DO i = 1, nev
  CALL ApplyM(mode(:, i), y)
  gram(:, i) = MATMUL(y, mode)
  gram(i, i) = gram(i, i) - 1.0_DFP
END DO
CALL Display(val=MAXVAL(ABS(gram)) .LT. 1.0E-10_DFP, &
             msg="error is below 1.0E-10 = ")

CONTAINS

! y = M x
SUBROUTINE ApplyM(x, y)
  REAL(DFP), CONTIGUOUS, INTENT(IN) :: x(:)
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: y(:)
  y = 4.0_DFP * x
  y(2:n) = y(2:n) + x(1:n - 1)
  y(1:n - 1) = y(1:n - 1) + x(2:n)
  y = y * h / 6.0_DFP
END SUBROUTINE ApplyM

! y = inv(K - sigma M) x
SUBROUTINE SolveShifted(x, y)
  REAL(DFP), CONTIGUOUS, INTENT(IN) :: x(:)
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: y(:)
  CALL SolveTridiag(2.0_DFP / h - sigma * h * 4.0_DFP / 6.0_DFP, &
                    -1.0_DFP / h - sigma * h / 6.0_DFP, x, y)
END SUBROUTINE SolveShifted

! Solve the tridiagonal system tridiag(off, diag, off) y = x. This is Gauss
! elimination without pivoting, which is safe here.
SUBROUTINE SolveTridiag(diag, off, x, y)
  REAL(DFP), INTENT(IN) :: diag, off
  REAL(DFP), INTENT(IN) :: x(:)
  REAL(DFP), INTENT(INOUT) :: y(:)
  REAL(DFP) :: pivot(n)
  INTEGER(I4B) :: i
  pivot(1) = diag
  y(1) = x(1)
  DO i = 2, n
    pivot(i) = diag - off * off / pivot(i - 1)
    y(i) = x(i) - off / pivot(i - 1) * y(i - 1)
  END DO
  y(n) = y(n) / pivot(n)
  DO i = n - 1, 1, -1
    y(i) = (y(i) - off * y(i + 1)) / pivot(i)
  END DO
END SUBROUTINE SolveTridiag

END PROGRAM main

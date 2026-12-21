!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Find the smallest eigenvalues with the shift-invert mode
!
! This tutorial uses the matrix of tutorial 1, with 200 rows.
!
! The Lanczos method finds large, well separated eigenvalues quickly. The
! smallest eigenvalues of this matrix are close to each other, so it needs
! many iterations to find them. The shift-invert mode works with the inverse
! of A - sigma I. An eigenvalue d of A then becomes 1 / (d - sigma). The
! eigenvalues near sigma become the largest ones, and converge quickly.
!
! The price is one linear solve per step, in place of a product. Read
! tutorial 1 first.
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

INTEGER(I4B), PARAMETER :: n = 200 ! size of the matrix
INTEGER(I4B), PARAMETER :: nev = 4 ! number of wanted eigenvalues
REAL(DFP), PARAMETER :: sigma = 0.0_DFP ! shift
TYPE(SymLanczos_) :: direct, inverse
REAL(DFP) :: d(nev), exact(nev)
INTEGER(I4B) :: i, info

exact = [(2.0_DFP - 2.0_DFP * COS(i * Pi / (n + 1)), i=1, nev)]
CALL Display(val=exact, msg="exact", orient="row", full=.TRUE.)

CALL Display("## Step 1: the direct way")

! "SA" means the smallest algebraic values
CALL Initiate(direct, n, nev, which="SA", maxIter=5000_I4B)
CALL Solve(direct, applyA=ApplyA)
CALL GetEigenPairs(direct, d, info=info)
CALL Display(val=direct%info, msg="info = ")
CALL Display(val=direct%numOp, msg="products with the matrix = ")
CALL Display(val=d, msg="eigenvalues", orient="row", full=.TRUE.)

CALL Display("## Step 2: the shift-invert mode")

! Mode 3 is the shift-invert mode. There is no second matrix, so
! isGeneralized is false. The wanted eigenvalues are those of the inverse with
! the largest magnitude, so which is "LM", not "SA".
CALL Initiate(inverse, n, nev, which="LM", mode=3_I4B, &
              isGeneralized=.FALSE.)
CALL Solve(inverse, solveOp=SolveShifted)

! GetEigenPairs needs the shift, to compute the eigenvalues of A
CALL GetEigenPairs(inverse, d, sigma=sigma, info=info)
CALL Display(val=inverse%info, msg="info = ")
CALL Display(val=inverse%numOp, msg="linear solves = ")
CALL Display(val=d, msg="eigenvalues", orient="row", full=.TRUE.)

CONTAINS

! y = A x. The solver calls this procedure, it never sees the matrix.
SUBROUTINE ApplyA(x, y)
  REAL(DFP), CONTIGUOUS, INTENT(IN) :: x(:)
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: y(:)
  y = 2.0_DFP * x
  y(2:n) = y(2:n) - x(1:n - 1)
  y(1:n - 1) = y(1:n - 1) - x(2:n)
END SUBROUTINE ApplyA

! y = inv(A - sigma I) x
SUBROUTINE SolveShifted(x, y)
  REAL(DFP), CONTIGUOUS, INTENT(IN) :: x(:)
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: y(:)
  CALL SolveTridiag(2.0_DFP - sigma, -1.0_DFP, x, y)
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

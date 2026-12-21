!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Find eigenvalues of a complex matrix near a shift
!
! The matrix is that of tutorial 1 with a complex diagonal:
!
!   A = tridiag(-1, 2 + 0.1 i, -1)
!
! Such matrices come from vibration problems with damping. The eigenvalues
! are 2 + 0.1 i - 2 cos(k pi / (n + 1)).
!
! The program finds the four eigenvalues closest to a complex shift, inside
! the spectrum. It uses the solver ComplexArnoldi_, and the shift-invert mode
! of tutorial 2.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE ArnoldiSolve_Method, ONLY: Solve
USE ArnoldiTypes, ONLY: ComplexArnoldi_
USE ComplexArnoldi_Method, ONLY: GetEigenPairs
USE ComplexArnoldi_Method, ONLY: Initiate
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pi
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 100 ! size of the matrix
INTEGER(I4B), PARAMETER :: nev = 4 ! number of wanted eigenvalues
COMPLEX(DFPC), PARAMETER :: diag = (2.0_DFP, 0.1_DFP) ! diagonal of A
COMPLEX(DFPC), PARAMETER :: off = (-1.0_DFP, 0.0_DFP) ! entries next to it
COMPLEX(DFPC), PARAMETER :: sigma = (1.0_DFP, 0.2_DFP) ! shift
TYPE(ComplexArnoldi_) :: solver
COMPLEX(DFPC) :: d(nev), z(n, nev), exact(n), y(n)
REAL(DFP) :: err, res
INTEGER(I4B) :: i, info

CALL Display("## Step 1: solve")

CALL Initiate(solver, n, nev, which="LM", mode=3_I4B, &
              isGeneralized=.FALSE.)
CALL Solve(solver, solveOp=SolveShifted)
CALL GetEigenPairs(solver, d, z, sigma=sigma, info=info)
CALL Display(val=solver%info, msg="info = ")
CALL Display(val=solver%numOp, msg="linear solves = ")

CALL Display("## Step 2: eigenvalues near the shift")

CALL Display(val=REAL(d, DFP), msg="real parts", orient="row", full=.TRUE.)
CALL Display(val=AIMAG(d), msg="imaginary parts", orient="row", &
             full=.TRUE.)

CALL Display("## Step 3: check the result")

! Compare each value with the closest exact eigenvalue
exact = [(diag - 2.0_DFP * COS(i * Pi / (n + 1)), i=1, n)]
err = 0.0_DFP
res = 0.0_DFP
DO i = 1, nev
  err = MAX(err, MINVAL(ABS(exact - d(i))))
  y = diag * z(:, i)
  y(2:n) = y(2:n) + off * z(1:n - 1, i)
  y(1:n - 1) = y(1:n - 1) + off * z(2:n, i)
  res = MAX(res, MAXVAL(ABS(y - d(i) * z(:, i))))
END DO
CALL Display(val=err .LT. 1.0E-10_DFP, &
             msg="errors are below 1.0E-10 = ")
CALL Display(val=res .LT. 1.0E-10_DFP, &
             msg="residuals are below 1.0E-10 = ")

CONTAINS

! y = inv(A - sigma I) x
SUBROUTINE SolveShifted(x, y)
  COMPLEX(DFPC), CONTIGUOUS, INTENT(IN) :: x(:)
  COMPLEX(DFPC), CONTIGUOUS, INTENT(INOUT) :: y(:)
  CALL SolveTridiag(diag - sigma, off, x, y)
END SUBROUTINE SolveShifted

! Solve the tridiagonal system tridiag(off, diag, off) y = x. This is Gauss
! elimination without pivoting, which is safe here.
SUBROUTINE SolveTridiag(diag, off, x, y)
  COMPLEX(DFPC), INTENT(IN) :: diag, off
  COMPLEX(DFPC), INTENT(IN) :: x(:)
  COMPLEX(DFPC), INTENT(INOUT) :: y(:)
  COMPLEX(DFPC) :: pivot(n)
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

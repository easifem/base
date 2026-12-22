!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Solve with GELSY for rank-deficient matrices
!
! GELSY gives the same minimum-norm solution and rank as GELSD. It also
! works for a singular square matrix. Wrong solver names set info.

PROGRAM main
USE GE_LinearSolveMethods, ONLY: Solve
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: a(4, 3), sq(3, 3), d(2, 2), b(4), x(3), xd(3), x2(2)
INTEGER(I4B) :: info, rank, rankd, ipiv(3)

! the third column is the sum of the first two, so the rank is 2
a(:, 1) = [1.0_DFP, 2.0_DFP, 0.0_DFP, 1.0_DFP]
a(:, 2) = [0.0_DFP, 1.0_DFP, 3.0_DFP, 1.0_DFP]
a(:, 3) = a(:, 1) + a(:, 2)
b = MATMUL(a, [1.0_DFP, 1.0_DFP, 0.0_DFP])

CALL Solve(X=xd, A=a, B=b, SolverName="GELSD", RANK=rankd, info=info)
CALL Solve(X=x, A=a, B=b, SolverName="GELSY", RANK=rank, info=info)
CALL OK(info == 0 .AND. rank == 2 .AND. rankd == 2, "GELSY, rank")
CALL OK(MAXVAL(ABS(x - xd)) < tol, "GELSY, same as GELSD")
CALL OK(MAXVAL(ABS(MATMUL(a, x) - b)) < tol, "GELSY, residual")
! the minimum-norm solution has no part along the null space (1, 1, -1)
CALL OK(ABS(x(1) + x(2) - x(3)) < tol, "GELSY, minimum norm")

! singular square matrix, solver name in lower case
sq = a(1:3, :)
CALL Solve(X=xd, A=sq, B=b(1:3), SolverName="gelsd", RANK=rankd, &
           info=info)
CALL Solve(X=x, A=sq, B=b(1:3), SolverName="gelsy", RANK=rank, info=info)
CALL OK(info == 0 .AND. rank == 2 .AND. MAXVAL(ABS(x - xd)) < tol, &
        "GELSY, singular square matrix")

! RCOND sets the effective rank
d = RESHAPE([1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0E-8_DFP], [2, 2])
CALL Solve(X=x2, A=d, B=[1.0_DFP, 1.0E-8_DFP], SolverName="GELSY", &
           RANK=rank, RCOND=1.0E-6_DFP, info=info)
CALL OK(info == 0 .AND. rank == 1 .AND. &
        MAXVAL(ABS(x2 - [1.0_DFP, 0.0_DFP])) < tol, "GELSY, RCOND")

! GESV returns the pivots
sq = RESHAPE([1.0_DFP, 4.0_DFP, 0.0_DFP, 2.0_DFP, 1.0_DFP, 1.0_DFP, &
              0.0_DFP, 1.0_DFP, 3.0_DFP], [3, 3])
CALL Solve(X=x, A=sq, B=[1.0_DFP, 2.0_DFP, 3.0_DFP], IPIV=ipiv, info=info)
CALL OK(info == 0 .AND. ipiv(1) == 2, "GESV, pivots")

! errors
CALL Solve(X=x, A=a, B=b, SolverName="NOPE", info=info)
CALL OK(info == -1000, "unknown SolverName")
CALL Solve(X=x, A=a, B=b, SolverName="GESV", info=info)
CALL OK(info == -1000, "GESV with a rectangular matrix")

END PROGRAM main

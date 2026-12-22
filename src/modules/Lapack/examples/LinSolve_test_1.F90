!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: LinSolve, which works in the storage of A and B
!
! The right hand side and the solution share B, so B needs
! MAX(SIZE(A,1), SIZE(A,2)) rows.

PROGRAM main
USE GE_LinearSolveMethods, ONLY: LinSolve
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: tall(5, 3), wide(2, 4), sq(3, 3), a(5, 3), aw(2, 4), as(3, 3)
REAL(DFP) :: xe(3), x(3), b(5), bw(4), b2(5, 2), x2(3, 2), b6(6, 2)
INTEGER(I4B) :: info

tall = RESHAPE([1.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP, &
                0.0_DFP, 1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, &
                0.0_DFP, 1.0_DFP, 4.0_DFP, 9.0_DFP, 16.0_DFP], [5, 3])
wide = RESHAPE([1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 1.0_DFP, &
                0.0_DFP, 0.0_DFP], [2, 4])
sq = RESHAPE([4.0_DFP, 2.0_DFP, 0.0_DFP, 1.0_DFP, 3.0_DFP, 1.0_DFP, &
              0.0_DFP, 1.0_DFP, 2.0_DFP], [3, 3])
xe = [1.0_DFP, 2.0_DFP, 3.0_DFP]

! X and B apart
a = tall
CALL LinSolve(X=x, A=a, B=MATMUL(tall, xe), SolverName="GELSY", info=info)
CALL OK(info == 0 .AND. Near(x, xe), "ge_linsolve_1, tall")

b2(:, 1) = MATMUL(tall, xe)
b2(:, 2) = -b2(:, 1)
a = tall
CALL LinSolve(X=x2, A=a, B=b2, info=info)
CALL OK(info == 0 .AND. Near(x2(:, 1), xe) .AND. Near(x2(:, 2), -xe), &
        "ge_linsolve_2, tall, two RHS")

! solution in B, tall matrix
a = tall
b = MATMUL(tall, xe)
CALL LinSolve(A=a, B=b, SolverName="GELSY", info=info)
CALL OK(info == 0 .AND. Near(b(1:3), xe), "ge_linsolve_3, tall")

! solution in B, wide matrix: B has 4 entries, the first 2 are the RHS
aw = wide
bw = [1.0_DFP, 2.0_DFP, 0.0_DFP, 0.0_DFP]
CALL LinSolve(A=aw, B=bw, SolverName="GELSY", info=info)
CALL OK(info == 0 .AND. Near(bw, [1.0_DFP, 1.0_DFP, 1.0_DFP, 0.0_DFP]), &
        "ge_linsolve_3, wide, minimum norm")

! solution in B, square matrix, transpose
as = sq
x = MATMUL(TRANSPOSE(sq), xe)
CALL LinSolve(A=as, B=x, isTranspose=.TRUE., info=info)
CALL OK(info == 0 .AND. Near(x, xe), "ge_linsolve_3, square, transpose")

! solution in B, B has more rows than needed
a = tall
b6 = 0.0_DFP
b6(1:5, 1) = MATMUL(tall, xe)
b6(1:5, 2) = 2.0_DFP * b6(1:5, 1)
b6(6, :) = 7.0_DFP
CALL LinSolve(A=a, B=b6, SolverName="GELSD", info=info)
CALL OK(info == 0 .AND. Near(b6(1:3, 1), xe) .AND. &
        Near(b6(1:3, 2), 2.0_DFP * xe) .AND. ALL(b6(6, :) == 7.0_DFP), &
        "ge_linsolve_4, B with an extra row")

CONTAINS

FUNCTION Near(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  !! computed values
  REAL(DFP), INTENT(IN) :: b(:)
  !! expected values
  LOGICAL :: ans
  !! true if all values agree within tol
  ans = MAXVAL(ABS(a - b)) < tol
END FUNCTION Near

END PROGRAM main

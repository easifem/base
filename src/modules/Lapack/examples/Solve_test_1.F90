!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Solve with square and rectangular matrices
!
! Every solver gives the exact solution of a consistent system. For an
! underdetermined system it gives the minimum-norm solution. For an
! inconsistent system the residual is orthogonal to the columns of A.

PROGRAM main
USE GE_LinearSolveMethods, ONLY: Solve
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
CHARACTER(5), PARAMETER :: names(4) = ["GELS ", "GELSD", "GELSS", "GELSY"]
REAL(DFP) :: sq(3, 3), tall(5, 3), wide(2, 4), xe(3), x(3), x4(4)
REAL(DFP) :: x2(3, 2), b2(5, 2), xw(5)
INTEGER(I4B) :: ii, info

sq = RESHAPE([4.0_DFP, 2.0_DFP, 0.0_DFP, 1.0_DFP, 3.0_DFP, 1.0_DFP, &
              0.0_DFP, 1.0_DFP, 2.0_DFP], [3, 3])
tall = RESHAPE([1.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP, &
                0.0_DFP, 1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, &
                0.0_DFP, 1.0_DFP, 4.0_DFP, 9.0_DFP, 16.0_DFP], [5, 3])
wide = RESHAPE([1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 1.0_DFP, &
                0.0_DFP, 0.0_DFP], [2, 4])
xe = [1.0_DFP, 2.0_DFP, 3.0_DFP]

! square matrix, default solver GESV
CALL Solve(X=x, A=sq, B=MATMUL(sq, xe), info=info)
CALL OK(info == 0 .AND. Near(x, xe), "square, GESV")

! square matrix, transpose
CALL Solve(X=x, A=sq, B=MATMUL(TRANSPOSE(sq), xe), isTranspose=.TRUE., &
           info=info)
CALL OK(info == 0 .AND. Near(x, xe), "square, GESV, transpose")

DO ii = 1, SIZE(names)
  ! more equations than unknowns, consistent
  x = 0.0_DFP
  CALL Solve(X=x, A=tall, B=MATMUL(tall, xe), SolverName=TRIM(names(ii)), &
             info=info)
  CALL OK(info == 0 .AND. Near(x, xe), "tall, "//TRIM(names(ii)))

  ! the same system given by its transpose
  x = 0.0_DFP
  CALL Solve(X=x, A=TRANSPOSE(tall), B=MATMUL(tall, xe), &
             SolverName=TRIM(names(ii)), isTranspose=.TRUE., info=info)
  CALL OK(info == 0 .AND. Near(x, xe), &
          "tall, transpose, "//TRIM(names(ii)))

  ! fewer equations than unknowns: x1 = 1, x2 + x3 = 2
  x4 = 0.0_DFP
  CALL Solve(X=x4, A=wide, B=[1.0_DFP, 2.0_DFP], &
             SolverName=TRIM(names(ii)), info=info)
  CALL OK(info == 0 .AND. &
          Near(x4, [1.0_DFP, 1.0_DFP, 1.0_DFP, 0.0_DFP]), &
          "wide, minimum norm, "//TRIM(names(ii)))

  ! inconsistent: the residual is orthogonal to the columns of A
  xw = [1.0_DFP, 3.0_DFP, 4.0_DFP, 8.0_DFP, 9.0_DFP]
  CALL Solve(X=x, A=tall, B=xw, SolverName=TRIM(names(ii)), info=info)
  CALL OK(info == 0 .AND. &
          MAXVAL(ABS(MATMUL(TRANSPOSE(tall), xw - MATMUL(tall, x)))) &
          < tol, "least squares, "//TRIM(names(ii)))

  ! two right hand sides
  b2(:, 1) = MATMUL(tall, xe)
  b2(:, 2) = 2.0_DFP * b2(:, 1)
  x2 = 0.0_DFP
  CALL Solve(X=x2, A=tall, B=b2, SolverName=TRIM(names(ii)), info=info)
  CALL OK(info == 0 .AND. Near(x2(:, 1), xe) .AND. &
          Near(x2(:, 2), 2.0_DFP * xe), "two RHS, "//TRIM(names(ii)))
END DO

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

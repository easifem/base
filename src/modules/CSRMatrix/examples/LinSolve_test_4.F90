!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: LinSolve with SuperLU, a new number of right-hand sides
!
! Description:
!   Regression test of issue 998. Before the fix, the first LinSolve
!   call fixed the number of right-hand sides. A later call with
!   another number stopped with "rhs Allocated but shape does not
!   match". Now LinSolve accepts any number of right-hand sides, and
!   the stored factors still work. The test solves with one, then two,
!   then three, then one right-hand side again. The residual
!   |A x - b| is checked after each solve.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: LinSolve
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 6
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: Ad(n, n) = RESHAPE(REAL([ &
                        4, 1, 0, 0, 3, 0, &
                        2, 1, 1, 0, 0, 0, &
                        0, 5, 2, 1, 0, 0, &
                        0, 0, 1, 6, 2, 0, &
                        1, 0, 0, 1, 4, 1, &
                        0, 0, 0, 0, 2, 3], DFP), [n, n])
!! non-symmetric matrix, given column by column
TYPE(CSRMatrix_) :: mat
INTEGER(I4B) :: info

CALL InitiateCSR(mat, Ad)

! Test 1: first solve with one right-hand side (LinSolve1)
BLOCK
  REAL(DFP) :: x(n), b(n)

  b = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]
  x = 0.0_DFP
  CALL LinSolve(x=x, a=mat, b=b, info=info)
  CALL OK(info .EQ. 0, "one rhs: info")
  CALL OK(Residual(Ad, x, b) .LT. tol, "one rhs: A x = b")
END BLOCK

! Test 2: two right-hand sides with the stored factors (LinSolve2)
BLOCK
  REAL(DFP) :: x(n, 2), b(n, 2)

  b(:, 1) = [-1.0_DFP, 0.5_DFP, 2.0_DFP, 0.0_DFP, 1.0_DFP, -3.0_DFP]
  b(:, 2) = [6.0_DFP, 5.0_DFP, 4.0_DFP, 3.0_DFP, 2.0_DFP, 1.0_DFP]
  x = 0.0_DFP
  CALL LinSolve(x=x, a=mat, b=b, isFactored=.TRUE._LGT, info=info)
  CALL OK(info .EQ. 0, "two rhs, stored factors: info")
  CALL OK(MAX(Residual(Ad, x(:, 1), b(:, 1)), &
              Residual(Ad, x(:, 2), b(:, 2))) .LT. tol, &
          "two rhs, stored factors: A x = b")
  CALL OK(SIZE(mat%slu%ferr) .EQ. 2, "two rhs: SIZE(ferr) is 2")
END BLOCK

! Test 3: three right-hand sides, the matrix is factored again
BLOCK
  REAL(DFP) :: x(n, 3), b(n, 3)
  INTEGER(I4B) :: jj

  DO jj = 1, 3
    b(:, jj) = REAL(jj, DFP) * [1.0_DFP, 0.0_DFP, 1.0_DFP, &
                                0.0_DFP, 1.0_DFP, 0.0_DFP]
  END DO
  x = 0.0_DFP
  CALL LinSolve(x=x, a=mat, b=b, isFactored=.FALSE._LGT, info=info)
  CALL OK(info .EQ. 0, "three rhs, factored again: info")
  CALL OK(MAX(Residual(Ad, x(:, 1), b(:, 1)), &
              Residual(Ad, x(:, 2), b(:, 2)), &
              Residual(Ad, x(:, 3), b(:, 3))) .LT. tol, &
          "three rhs, factored again: A x = b")
END BLOCK

! Test 4: back to one right-hand side, in place (LinSolve3)
BLOCK
  REAL(DFP) :: b(n), b0(n)

  b0 = [0.0_DFP, 1.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 1.0_DFP]
  b = b0
  CALL LinSolve(a=mat, b=b, isFactored=.TRUE._LGT, info=info)
  CALL OK(info .EQ. 0, "one rhs again, stored factors: info")
  CALL OK(Residual(Ad, b, b0) .LT. tol, &
          "one rhs again, stored factors: A x = b")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! CSR matrix with the nonzero entries of a dense matrix
SUBROUTINE InitiateCSR(obj, dense)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: dense(:, :)

  REAL(DFP) :: A(SIZE(dense))
  INTEGER(I4B) :: IA(SIZE(dense, 1) + 1), JA(SIZE(dense)), ii, jj, nnz

  nnz = 0
  IA(1) = 1
  DO ii = 1, SIZE(dense, 1)
    DO jj = 1, SIZE(dense, 2)
      IF (dense(ii, jj) .NE. 0.0_DFP) THEN
        nnz = nnz + 1
        A(nnz) = dense(ii, jj)
        JA(nnz) = jj
      END IF
    END DO
    IA(ii + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE InitiateCSR

! Largest entry of |A x - b|
FUNCTION Residual(dense, x, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: dense(:, :)
  REAL(DFP), INTENT(IN) :: x(:)
  REAL(DFP), INTENT(IN) :: b(:)
  REAL(DFP) :: ans

  ans = MAXVAL(ABS(MATMUL(dense, x) - b))
END FUNCTION Residual

END PROGRAM main

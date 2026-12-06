!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: GetBlockColumn with addContribution keeps the old VALUE
!
! Description:
!   Regression test for issue #685. With addContribution, GetBlockColumn
!   adds scale times the column (or the sum of several columns) to
!   VALUE. The old content of VALUE in the rows of ivar is kept.
!   The rows use a DOF object in FMT_DOF with U (rows 1 to 4) and
!   P (rows 5 and 6).

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetBlockColumn
USE CSRMatrix_Method, ONLY: Initiate
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nrow = 6, ncol = 8
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(CSRMatrix_) :: mat
REAL(DFP) :: Ad(nrow, ncol), VALUE(nrow)

CALL DenseMatrix(Ad)
CALL InitiateBlockMatrix(mat, Ad)

! Test 1: one column, rows of P (ivar = 2), A(5, 6) is not stored
BLOCK
  VALUE = 5.0_DFP
  CALL GetBlockColumn(obj=mat, ivar=2_I4B, iColumn=6_I4B, VALUE=VALUE, &
                      scale=3.0_DFP, addContribution=.TRUE._LGT)
  CALL OK(ALL(ABS(VALUE(5:6) - (5.0_DFP + 3.0_DFP * Ad(5:6, 6))) &
              .LT. tol), "one column: VALUE + scale * column")
  CALL OK(ALL(VALUE(1:4) .EQ. 5.0_DFP), &
          "one column: rows 1 to 4 are not changed")
END BLOCK

! Test 2: two columns, rows of U (ivar = 1), A(2, 3) is not stored
BLOCK
  VALUE = 1.0_DFP
  CALL GetBlockColumn(obj=mat, ivar=1_I4B, iColumn=[3_I4B, 4_I4B], &
                      VALUE=VALUE, scale=2.0_DFP, &
                      addContribution=.TRUE._LGT)
  CALL OK(ALL(ABS(VALUE(1:4) - (1.0_DFP + 2.0_DFP * (Ad(1:4, 3) &
              + Ad(1:4, 4)))) .LT. tol), &
          "two columns: VALUE + scale * sum of columns")
  CALL OK(ALL(VALUE(5:6) .EQ. 1.0_DFP), &
          "two columns: rows 5 and 6 are not changed")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Dense 6 x 8 matrix, A(i, j) = 10 i + j, with three zero entries
SUBROUTINE DenseMatrix(ans)
  REAL(DFP), INTENT(OUT) :: ans(:, :)
  INTEGER(I4B) :: ii, kk

  DO kk = 1, SIZE(ans, 2)
    DO ii = 1, SIZE(ans, 1)
      ans(ii, kk) = REAL(10 * ii + kk, DFP)
    END DO
  END DO
  ans(2, 3) = 0.0_DFP
  ans(5, 6) = 0.0_DFP
  ans(3, 7) = 0.0_DFP
END SUBROUTINE DenseMatrix

! CSR matrix with the nonzero entries of dense, and the DOF objects
SUBROUTINE InitiateBlockMatrix(obj, dense)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: dense(:, :)

  REAL(DFP) :: A(SIZE(dense))
  INTEGER(I4B) :: IA(SIZE(dense, 1) + 1), JA(SIZE(dense)), ii, kk, nnz

  nnz = 0
  IA(1) = 1
  DO ii = 1, SIZE(dense, 1)
    DO kk = 1, SIZE(dense, 2)
      IF (dense(ii, kk) .NE. 0.0_DFP) THEN
        nnz = nnz + 1
        A(nnz) = dense(ii, kk)
        JA(nnz) = kk
      END IF
    END DO
    IA(ii + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz), &
                ncol=SIZE(dense, 2))
  CALL Initiate(obj=obj%csr%idof, tNodes=[2, 2], names=['U', 'P'], &
                spacecompo=[2, 1], timecompo=[1, 1], storagefmt=FMT_DOF)
  CALL Initiate(obj=obj%csr%jdof, tNodes=[2], names=['V'], &
                spacecompo=[2], timecompo=[2], storagefmt=FMT_DOF)
END SUBROUTINE InitiateBlockMatrix

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetBlockColumn with a global column number
!
! Description:
!   The matrix has 6 rows and 8 columns. The rows use a DOF object
!   in FMT_DOF with two physical variables: U (2 space components,
!   2 nodes, rows 1 to 4) and P (1 component, 2 nodes, rows 5 and 6).
!   GetBlockColumn returns the part of a column that lies in the rows
!   of one physical variable (ivar). Entries outside this block are
!   not changed. Entries that are not stored are returned as zero.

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

Ad = DenseMatrix()
CALL InitiateBlockMatrix(mat, Ad)

! Test 1: column 3 in the rows of U (ivar = 1)
BLOCK
  VALUE = -1.0_DFP
  CALL GetBlockColumn(obj=mat, ivar=1_I4B, iColumn=3_I4B, VALUE=VALUE)
  CALL OK(ALL(ABS(VALUE(1:4) - Ad(1:4, 3)) .LT. tol), &
          "ivar = 1: rows 1 to 4 hold column 3")
  CALL OK(ALL(VALUE(5:6) .EQ. -1.0_DFP), &
          "ivar = 1: rows 5 and 6 are not changed")
END BLOCK

! Test 2: column 6 in the rows of P (ivar = 2), with A(5, 6) not stored
BLOCK
  VALUE = -1.0_DFP
  CALL GetBlockColumn(obj=mat, ivar=2_I4B, iColumn=6_I4B, VALUE=VALUE)
  CALL OK(ALL(ABS(VALUE(5:6) - Ad(5:6, 6)) .LT. tol), &
          "ivar = 2: rows 5 and 6 hold column 6")
  CALL OK(ALL(VALUE(1:4) .EQ. -1.0_DFP), &
          "ivar = 2: rows 1 to 4 are not changed")
END BLOCK

! Test 3: without addContribution, scale is not used
BLOCK
  VALUE = -1.0_DFP
  CALL GetBlockColumn(obj=mat, ivar=1_I4B, iColumn=3_I4B, VALUE=VALUE, &
                      scale=2.0_DFP)
  CALL OK(ALL(ABS(VALUE(1:4) - Ad(1:4, 3)) .LT. tol), &
          "scale without addContribution")
END BLOCK

! Test 4: addContribution adds scale times the column to VALUE
BLOCK
  VALUE = 1.0_DFP
  CALL GetBlockColumn(obj=mat, ivar=1_I4B, iColumn=3_I4B, VALUE=VALUE, &
                      scale=2.0_DFP, addContribution=.TRUE._LGT)
  CALL OK(ALL(ABS(VALUE(1:4) - (1.0_DFP + 2.0_DFP * Ad(1:4, 3))) &
              .LT. tol), "addContribution: VALUE + scale * column")
  CALL OK(ALL(VALUE(5:6) .EQ. 1.0_DFP), &
          "addContribution: rows 5 and 6 are not changed")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Dense 6 x 8 matrix, A(i, j) = 10 i + j, with three zero entries
FUNCTION DenseMatrix() RESULT(ans)
  REAL(DFP) :: ans(nrow, ncol)
  INTEGER(I4B) :: ii, jj

  DO jj = 1, ncol
    DO ii = 1, nrow
      ans(ii, jj) = REAL(10 * ii + jj, DFP)
    END DO
  END DO
  ans(2, 3) = 0.0_DFP
  ans(5, 6) = 0.0_DFP
  ans(3, 7) = 0.0_DFP
END FUNCTION DenseMatrix

! CSR matrix with the nonzero entries of dense, and the DOF objects
! rows: U (2 space components) and P (1 component), 2 nodes each
! columns: V (2 space and 2 time components), 2 nodes
SUBROUTINE InitiateBlockMatrix(obj, dense)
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
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz), &
                ncol=SIZE(dense, 2))
  CALL Initiate(obj=obj%csr%idof, tNodes=[2, 2], names=['U', 'P'], &
                spacecompo=[2, 1], timecompo=[1, 1], storagefmt=FMT_DOF)
  CALL Initiate(obj=obj%csr%jdof, tNodes=[2], names=['V'], &
                spacecompo=[2], timecompo=[2], storagefmt=FMT_DOF)
END SUBROUTINE InitiateBlockMatrix

END PROGRAM main

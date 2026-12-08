!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: GetBlockColumn with addContribution = .FALSE. overwrites
!   VALUE
!
! Description:
!   csrMat_getBlockColumn1 and csrMat_getBlockColumn1b used to test
!   only whether addContribution is present. So addContribution =
!   .FALSE. added the column to VALUE. Now .FALSE. works as an absent
!   argument: VALUE is overwritten in the rows of ivar (issue #733).
!
!   The matrix has 6 rows and 8 columns, A(i, j) = 10 i + j, with
!   A(2, 3) = 0 not stored. The rows use a DOF object in FMT_DOF:
!   U (rows 1 to 4) and P (rows 5 and 6).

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

! Test 1: one column, addContribution = .FALSE.
BLOCK
  VALUE = 1.0_DFP
  CALL GetBlockColumn(obj=mat, ivar=1_I4B, iColumn=3_I4B, &
                      VALUE=VALUE, addContribution=.FALSE._LGT)
  CALL OK(ALL(ABS(VALUE(1:4) - Ad(1:4, 3)) .LT. tol), &
          "getBlockColumn1: addContribution = .FALSE.")
  CALL OK(ALL(VALUE(5:6) .EQ. 1.0_DFP), &
          "getBlockColumn1: rows 5 and 6 are not changed")
END BLOCK

! Test 2: two columns, addContribution = .FALSE.
BLOCK
  VALUE = 1.0_DFP
  CALL GetBlockColumn(obj=mat, ivar=1_I4B, iColumn=[3_I4B, 5_I4B], &
                      VALUE=VALUE, addContribution=.FALSE._LGT)
  CALL OK(ALL(ABS(VALUE(1:4) - (Ad(1:4, 3) + Ad(1:4, 5))) .LT. tol), &
          "getBlockColumn1b: addContribution = .FALSE.")
END BLOCK

! Test 3: addContribution = .TRUE. still adds scale * column
BLOCK
  VALUE = 1.0_DFP
  CALL GetBlockColumn(obj=mat, ivar=1_I4B, iColumn=3_I4B, &
                      VALUE=VALUE, scale=2.0_DFP, &
                      addContribution=.TRUE._LGT)
  CALL OK(ALL(ABS(VALUE(1:4) - (1.0_DFP + 2.0_DFP * Ad(1:4, 3))) &
              .LT. tol), "getBlockColumn1: addContribution = .TRUE.")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Dense 6 x 8 matrix, A(i, j) = 10 i + j, with A(2, 3) = 0
FUNCTION DenseMatrix() RESULT(ans)
  REAL(DFP) :: ans(nrow, ncol)
  INTEGER(I4B) :: ii, jj

  DO jj = 1, ncol
    DO ii = 1, nrow
      ans(ii, jj) = REAL(10 * ii + jj, DFP)
    END DO
  END DO
  ans(2, 3) = 0.0_DFP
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

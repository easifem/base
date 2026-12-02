!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetBlockColumn with a space and a time component
!
! Description:
!   The matrix has 6 rows and 8 columns. The rows use a DOF object
!   in FMT_DOF with two physical variables: U (2 space components,
!   2 nodes, rows 1 to 4) and P (1 component, 2 nodes, rows 5 and 6).
!   The columns use a DOF object with one physical variable V
!   (jvar = 1, 2 space and 2 time components, 2 nodes). The space
!   component s and the time component t give the DOF
!   k = s + 2 (t - 1). Node n of DOF k is column 2 (k - 1) + n.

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

! Test 1: node 2, space 2, time 1 (DOF 2) is column 4, ivar = 1
BLOCK
  VALUE = -1.0_DFP
  CALL GetBlockColumn(obj=mat, ivar=1_I4B, jvar=1_I4B, nodenum=2_I4B, &
                      spacecompo=2_I4B, timecompo=1_I4B, VALUE=VALUE)
  CALL OK(ALL(ABS(VALUE(1:4) - Ad(1:4, 4)) .LT. tol), &
          "space 2, time 1, node 2: rows 1 to 4 hold column 4")
  CALL OK(ALL(VALUE(5:6) .EQ. -1.0_DFP), &
          "space 2, time 1, node 2: rows 5 and 6 are not changed")
END BLOCK

! Test 2: node 1, space 1, time 2 (DOF 3) is column 5, ivar = 2
BLOCK
  VALUE = -1.0_DFP
  CALL GetBlockColumn(obj=mat, ivar=2_I4B, jvar=1_I4B, nodenum=1_I4B, &
                      spacecompo=1_I4B, timecompo=2_I4B, VALUE=VALUE)
  CALL OK(ALL(ABS(VALUE(5:6) - Ad(5:6, 5)) .LT. tol), &
          "space 1, time 2, node 1: rows 5 and 6 hold column 5")
END BLOCK

! Test 3: addContribution adds scale times the column to VALUE
BLOCK
  VALUE = 1.0_DFP
  CALL GetBlockColumn(obj=mat, ivar=1_I4B, jvar=1_I4B, nodenum=2_I4B, &
                      spacecompo=2_I4B, timecompo=1_I4B, VALUE=VALUE, &
                      scale=2.0_DFP, addContribution=.TRUE._LGT)
  CALL OK(ALL(ABS(VALUE(1:4) - (1.0_DFP + 2.0_DFP * Ad(1:4, 4))) &
              .LT. tol), "addContribution: VALUE + scale * column")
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

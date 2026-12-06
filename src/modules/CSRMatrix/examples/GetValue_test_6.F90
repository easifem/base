!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: GetValue with storageFMT when rows and columns have
!   different degrees of freedom
!
! Description:
!   Regression test for issue #972. obj_Get1 used the row DOF alone to
!   convert the element matrix, so it failed when the column DOF had a
!   different number of degrees of freedom.
!
!   The matrix is 6 by 3, dense, entry (i, j) = 10 i + j. The rows use
!   a DOF object with one variable of 2 components on 3 nodes. The
!   columns use one variable of 1 component on 3 nodes. Both are in
!   FMT_NODES, so row (node a, dof k) is 2 (a - 1) + k and column of
!   node a is a.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetValue
USE CSRMatrix_Method, ONLY: Initiate
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nrow0 = 6, ncol0 = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: mat

CALL InitiateMat(mat)

! Test 1: FMT_DOF; rows (dof 1: nodes 1, 2), (dof 2: nodes 1, 2) are
! global rows [1, 3, 2, 4]; columns of nodes 1, 2 are [1, 2]
BLOCK
  REAL(DFP) :: VALUE(4, 2)
  INTEGER(I4B) :: nrow, ncol

  VALUE = -1.0_DFP
  CALL GetValue(obj=mat, nodenum=[1_I4B, 2_I4B], storageFMT=FMT_DOF, &
                VALUE=VALUE, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 2, "FMT_DOF: nrow, ncol")
  CALL OK(ALL(ABS(VALUE - Expected([1, 3, 2, 4], [1, 2])) .LT. tol), &
          "FMT_DOF: nodes [1, 2]")
END BLOCK

! Test 2: FMT_NODES; global rows [1, 2, 3, 4], columns [1, 2]
BLOCK
  REAL(DFP) :: VALUE(4, 2)
  INTEGER(I4B) :: nrow, ncol

  VALUE = -1.0_DFP
  CALL GetValue(obj=mat, nodenum=[1_I4B, 2_I4B], storageFMT=FMT_NODES, &
                VALUE=VALUE, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 2, "FMT_NODES: nrow, ncol")
  CALL OK(ALL(ABS(VALUE - Expected([1, 2, 3, 4], [1, 2])) .LT. tol), &
          "FMT_NODES: nodes [1, 2]")
END BLOCK

! Test 3: FMT_DOF with nodes [3, 1]; rows [5, 1, 6, 2], columns [3, 1]
BLOCK
  REAL(DFP) :: VALUE(4, 2)
  INTEGER(I4B) :: nrow, ncol

  CALL GetValue(obj=mat, nodenum=[3_I4B, 1_I4B], storageFMT=FMT_DOF, &
                VALUE=VALUE, nrow=nrow, ncol=ncol)
  CALL OK(ALL(ABS(VALUE - Expected([5, 1, 6, 2], [3, 1])) .LT. tol), &
          "FMT_DOF: nodes [3, 1]")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Dense 6 by 3 matrix in CSR format with its row and column DOF
SUBROUTINE InitiateMat(obj)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj

  REAL(DFP) :: A(nrow0 * ncol0)
  INTEGER(I4B) :: IA(nrow0 + 1), JA(nrow0 * ncol0), ii, jj, nnz

  nnz = 0
  IA(1) = 1
  DO ii = 1, nrow0
    DO jj = 1, ncol0
      nnz = nnz + 1
      A(nnz) = REAL(10 * ii + jj, DFP)
      JA(nnz) = jj
    END DO
    IA(ii + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A, IA=IA, JA=JA, ncol=ncol0)

  CALL Initiate(obj=obj%csr%idof, tNodes=[3], names=["U"], &
                spacecompo=[2], timecompo=[1], storagefmt=FMT_NODES)
  CALL Initiate(obj=obj%csr%jdof, tNodes=[3], names=["P"], &
                spacecompo=[1], timecompo=[1], storagefmt=FMT_NODES)
END SUBROUTINE InitiateMat

! Dense block of the matrix for global rows irow and columns icol
PURE FUNCTION Expected(irow, icol) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: irow(:)
  INTEGER(I4B), INTENT(IN) :: icol(:)
  REAL(DFP) :: ans(SIZE(irow), SIZE(icol))

  INTEGER(I4B) :: i, j

  DO j = 1, SIZE(icol)
    DO i = 1, SIZE(irow)
      ans(i, j) = REAL(10 * irow(i) + icol(j), DFP)
    END DO
  END DO
END FUNCTION Expected

END PROGRAM main

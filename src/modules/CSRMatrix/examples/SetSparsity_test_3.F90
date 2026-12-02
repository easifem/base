!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: SetSparsity for blocks of physical variables (ivar, jvar)
!
! Description:
!   Uses a DOF in FMT_DOF with two physical variables: V (3 nodes,
!   2 components) and P (2 nodes, 1 component). The matrix has 8 rows
!   and columns ordered as V1(1:3), V2(4:6), P(7:8). Row and column
!   numbers are node numbers of variable ivar and jvar. Test 1 uses
!   SetSparsity(obj, row, col, ivar, jvar) with one row per call; test 2
!   uses the version with many rows and IntVector_ columns.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: IntVector_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetSparsity
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: I4B
USE IntVector_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: dof
INTEGER(I4B) :: empty(0)

CALL Initiate(obj=dof, tNodes=[3_I4B, 2_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, 1_I4B], timecompo=[1_I4B, 1_I4B], &
              storagefmt=FMT_DOF)

! Test 1: one row per call, all four blocks
BLOCK
  TYPE(CSRMatrix_) :: mat
  CALL Initiate(obj=mat, ncol=8_I4B, nrow=8_I4B, idof=dof, jdof=dof)
  ! V node 1 with P nodes 2, 1: rows 1, 4 and columns 8, 7
  CALL SetSparsity(obj=mat, row=1_I4B, col=[2_I4B, 1_I4B], &
                   ivar=1_I4B, jvar=2_I4B)
  ! P node 2 with V node 3: row 8 and columns 3, 6
  CALL SetSparsity(obj=mat, row=2_I4B, col=[3_I4B], &
                   ivar=2_I4B, jvar=1_I4B)
  ! V node 1 with V node 1 (repeated): rows 1, 4 and columns 1, 4
  CALL SetSparsity(obj=mat, row=1_I4B, col=[1_I4B, 1_I4B], &
                   ivar=1_I4B, jvar=1_I4B)
  ! P node 1 with no columns: nothing added
  CALL SetSparsity(obj=mat, row=1_I4B, col=empty, &
                   ivar=2_I4B, jvar=2_I4B)
  CALL SetSparsity(mat)
  CALL OK(mat%csr%nnz .EQ. 10_I4B, "one row per call: nnz")
  CALL OK(ALL(mat%csr%IA .EQ. [1, 5, 5, 5, 9, 9, 9, 9, 11]), &
          "one row per call: IA")
  CALL OK(ALL(mat%csr%JA .EQ. [1, 4, 7, 8, 1, 4, 7, 8, 3, 6]), &
          "one row per call: JA")
  CALL OK(SIZE(mat%A) .EQ. 10_I4B, "one row per call: size of A")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: many rows per call, block (V, V)
BLOCK
  TYPE(CSRMatrix_) :: mat
  TYPE(IntVector_) :: col(2)
  CALL Initiate(obj=mat, ncol=8_I4B, nrow=8_I4B, idof=dof, jdof=dof)
  ! V node 1 with V node 1 (repeated): rows 1, 4 and columns 1, 4
  CALL Initiate(obj=col(1), val=[1_I4B, 1_I4B])
  ! V node 3 with V nodes 3, 2: rows 3, 6 and columns 2, 3, 5, 6
  CALL Initiate(obj=col(2), val=[3_I4B, 2_I4B])
  CALL SetSparsity(obj=mat, row=[1_I4B, 3_I4B], col=col, &
                   ivar=1_I4B, jvar=1_I4B)
  CALL SetSparsity(mat)
  CALL OK(mat%csr%nnz .EQ. 12_I4B, "many rows: nnz")
  CALL OK(ALL(mat%csr%IA .EQ. [1, 3, 3, 7, 9, 9, 13, 13, 13]), &
          "many rows: IA")
  CALL OK(ALL(mat%csr%JA .EQ. [1, 4, 2, 3, 5, 6, 1, 4, 2, 3, 5, 6]), &
          "many rows: JA")
  CALL OK(SIZE(mat%A) .EQ. 12_I4B, "many rows: size of A")
  CALL DEALLOCATE(mat)
END BLOCK

CALL DEALLOCATE(dof)

END PROGRAM main

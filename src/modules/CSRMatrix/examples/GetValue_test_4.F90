!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetValue copies one block (row dof, column dof) of a block
! matrix into another CSR matrix
!
! Description:
!   obj1 has two physical variables on 3 nodes: "V" with two space
!   components (global dofs 1 and 2) and "P" with one component (global
!   dof 3), stored in FMT_NODES. It is 9 by 9 and entry (i, j) is
!   10 i + j. obj2 has one variable "U" with one component on the same
!   3 nodes; it is 3 by 3. GetValue copies the block
!   (V, y) x (P) of obj1 into obj2: obj2(i, j) = obj1((i - 1) * 3 + 2,
!   (j - 1) * 3 + 3). The options of obj2 are 1 by default.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: DOF_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetValue
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Set
USE CSRMatrix_Method, ONLY: SetSparsity
USE DOF_Method, ONLY: DOFInitiate => Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: tnodes = 3, n1 = 9
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: mat1, mat2
TYPE(DOF_) :: dof1, dof2
INTEGER(I4B) :: ii, jj

! obj1: two variables, 9 by 9
CALL DOFInitiate(obj=dof1, tNodes=[tnodes, tnodes], names=["V", "P"], &
                 spacecompo=[2_I4B, 1_I4B], timecompo=[1_I4B, 1_I4B], &
                 storagefmt=FMT_NODES)
CALL Initiate(obj=mat1, nrow=n1, ncol=n1, idof=dof1, jdof=dof1)
DO ii = 1, tnodes
  CALL SetSparsity(obj=mat1, row=ii, col=[1_I4B, 2_I4B, 3_I4B])
END DO
CALL SetSparsity(obj=mat1)
DO jj = 1, n1
  DO ii = 1, n1
    CALL Set(obj=mat1, irow=ii, icolumn=jj, VALUE=Entry(ii, jj))
  END DO
END DO

! obj2: one variable, 3 by 3
CALL DOFInitiate(obj=dof2, tNodes=[tnodes], names=["U"], &
                 spacecompo=[1_I4B], timecompo=[1_I4B], &
                 storagefmt=FMT_NODES)
CALL Initiate(obj=mat2, nrow=tnodes, ncol=tnodes, idof=dof2, jdof=dof2)
DO ii = 1, tnodes
  CALL SetSparsity(obj=mat2, row=ii, col=[1_I4B, 2_I4B, 3_I4B])
END DO
CALL SetSparsity(obj=mat2)
CALL Set(obj=mat2, VALUE=0.0_DFP)

! Test 1: copy the block (V, y) x (P) of obj1 into obj2
BLOCK
  REAL(DFP) :: VALUE(tnodes, tnodes), expected(tnodes, tnodes)
  INTEGER(I4B) :: nrow, ncol, ierr

  ierr = -1
  CALL GetValue(obj1=mat1, obj2=mat2, ivar1=1_I4B, jvar1=2_I4B, &
                ispacecompo1=2_I4B, jspacecompo1=1_I4B, ierr=ierr)
  CALL OK(ierr .EQ. 0, "copy block: ierr is 0")

  DO jj = 1, tnodes
    DO ii = 1, tnodes
      expected(ii, jj) = Entry((ii - 1) * 3 + 2, (jj - 1) * 3 + 3)
    END DO
  END DO

  VALUE = 0.0_DFP
  CALL GetValue(obj=mat2, irow=[1_I4B, 2_I4B, 3_I4B], &
                icolumn=[1_I4B, 2_I4B, 3_I4B], VALUE=VALUE, nrow=nrow, &
                ncol=ncol)
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "copy block: obj2 holds (V, y) x (P) of obj1")
END BLOCK

! Test 2: with no options the block (V, x) x (V, x) is copied
BLOCK
  REAL(DFP) :: VALUE(tnodes, tnodes), expected(tnodes, tnodes)
  INTEGER(I4B) :: nrow, ncol

  CALL GetValue(obj1=mat1, obj2=mat2)

  DO jj = 1, tnodes
    DO ii = 1, tnodes
      expected(ii, jj) = Entry((ii - 1) * 3 + 1, (jj - 1) * 3 + 1)
    END DO
  END DO

  VALUE = 0.0_DFP
  CALL GetValue(obj=mat2, irow=[1_I4B, 2_I4B, 3_I4B], &
                icolumn=[1_I4B, 2_I4B, 3_I4B], VALUE=VALUE, nrow=nrow, &
                ncol=ncol)
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "default options: obj2 holds (V, x) x (V, x) of obj1")
END BLOCK

CALL DEALLOCATE(mat1)
CALL DEALLOCATE(mat2)

CONTAINS

! Value stored in obj1 at global row i and column j
PURE FUNCTION Entry(i, j) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: i
  INTEGER(I4B), INTENT(IN) :: j
  REAL(DFP) :: ans

  ans = REAL(10 * i + j, DFP)
END FUNCTION Entry

END PROGRAM main

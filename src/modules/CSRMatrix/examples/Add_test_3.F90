!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Add to a CSR matrix by space and time components
!
! Description:
!   The matrix has two nodes and one physical variable U with two
!   space components and two time components, so four dofs per node.
!   The local dof of (space s, time t) is s + 2*(t-1). The storage
!   format is FMT_NODES, so row 4*(node-1)+idof holds that dof. The
!   sparsity pattern is full (8x8).
!
!   The test adds one entry (obj_Add9) and scalars on sets of rows and
!   columns given by node lists and space and time components
!   (obj_Add12, obj_Add13, obj_Add14). Each result is compared with a
!   dense matrix.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: DOF_
USE CSRMatrix_Method, ONLY: Add
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: tdof = 4, nns = 2, n = tdof * nns
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: mat
TYPE(DOF_) :: dofobj
REAL(DFP) :: expected(n, n)

CALL Initiate(obj=dofobj, tNodes=[nns], names=['U'], spacecompo=[2], &
              timecompo=[2], storageFMT=FMT_NODES)
CALL InitiateFull(mat, dofobj)

! Test 1: one entry by space and time components (obj_Add9)
BLOCK
  mat%A = 0.0_DFP
  CALL Add(obj=mat, iNodeNum=2, jNodeNum=1, ivar=1, jvar=1, &
           ispacecompo=1, itimecompo=2, jspacecompo=2, jtimecompo=1, &
           VALUE=3.0_DFP, scale=2.0_DFP)
  ! row: node 2, idof 3 = 7; col: node 1, idof 2 = 2
  expected = 0.0_DFP
  expected(7, 2) = 6.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add9: entry (7, 2)")
END BLOCK

! Test 2: node lists, one space and time component (obj_Add12)
BLOCK
  mat%A = 0.0_DFP
  CALL Add(obj=mat, iNodeNum=[1, 2], jNodeNum=[1], ivar=1, jvar=1, &
           ispacecompo=2, itimecompo=1, jspacecompo=1, jtimecompo=2, &
           VALUE=1.0_DFP, scale=1.0_DFP)
  ! rows: idof 2 of nodes 1, 2 = 2, 6; col: idof 3 of node 1 = 3
  expected = 0.0_DFP
  expected([2, 6], [3]) = 1.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add12: rows [2, 6], column 3")
END BLOCK

! Test 3: node lists, several time components (obj_Add13)
BLOCK
  mat%A = 0.0_DFP
  CALL Add(obj=mat, iNodeNum=[1, 2], jNodeNum=[2], ivar=1, jvar=1, &
           ispacecompo=1, itimecompo=[1, 2], jspacecompo=2, &
           jtimecompo=[1, 2], VALUE=2.0_DFP, scale=1.0_DFP)
  ! rows: idof 1, 3 of nodes 1, 2 = 1, 3, 5, 7
  ! cols: idof 2, 4 of node 2 = 6, 8
  expected = 0.0_DFP
  expected([1, 3, 5, 7], [6, 8]) = 2.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add13: rows [1, 3, 5, 7], columns [6, 8]")
END BLOCK

! Test 4: node lists, several space components (obj_Add14)
BLOCK
  mat%A = 0.0_DFP
  CALL Add(obj=mat, iNodeNum=[2], jNodeNum=[1, 2], ivar=1, jvar=1, &
           ispacecompo=[1, 2], itimecompo=2, jspacecompo=[1], &
           jtimecompo=1, VALUE=1.0_DFP, scale=-1.0_DFP)
  ! rows: idof 3, 4 of node 2 = 7, 8; cols: idof 1 of nodes 1, 2 = 1, 5
  expected = 0.0_DFP
  expected([7, 8], [1, 5]) = -1.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add14: rows [7, 8], columns [1, 5]")
END BLOCK

CALL DEALLOCATE(mat)
CALL DEALLOCATE(dofobj)

CONTAINS

! CSR matrix with a full pattern and zero values
SUBROUTINE InitiateFull(amat, adof)
  TYPE(CSRMatrix_), INTENT(INOUT) :: amat
  TYPE(DOF_), INTENT(IN) :: adof

  INTEGER(I4B) :: irow, icol

  CALL Initiate(obj=amat, ncol=n, nrow=n, idof=adof, jdof=adof, &
                nnz=n * n)
  DO irow = 1, n + 1
    amat%csr%IA(irow) = (irow - 1) * n + 1
  END DO
  DO irow = 1, n
    DO icol = 1, n
      amat%csr%JA((irow - 1) * n + icol) = icol
    END DO
  END DO
  amat%A = 0.0_DFP
END SUBROUTINE InitiateFull

! Dense copy of a CSR matrix
FUNCTION ToDense(amat) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: amat
  REAL(DFP) :: ans(n, n)

  INTEGER(I4B) :: irow, kk

  ans = 0.0_DFP
  DO irow = 1, n
    DO kk = amat%csr%IA(irow), amat%csr%IA(irow + 1) - 1
      ans(irow, amat%csr%JA(kk)) = amat%A(kk)
    END DO
  END DO
END FUNCTION ToDense

END PROGRAM main

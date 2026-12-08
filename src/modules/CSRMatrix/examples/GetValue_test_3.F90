!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetValue of a block matrix with two physical variables, by
! (ivar, idof) and by (ivar, spacecompo, timecompo)
!
! Description:
!   Two physical variables live on 3 nodes: "V" with two space
!   components (global dofs 1 and 2) and "P" with one component
!   (global dof 3). The DOF object stores the values in FMT_NODES, so
!   the global index of (node, global dof) is (node - 1) * 3 + dof.
!   The matrix is 9 by 9 with all entries in the pattern.
!   Entry (i, j) is 10 i + j.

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

INTEGER(I4B), PARAMETER :: tnodes = 3, tdof = 3, n = tnodes * tdof
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: mat
TYPE(DOF_) :: dof
INTEGER(I4B) :: ii, jj

CALL DOFInitiate(obj=dof, tNodes=[tnodes, tnodes], names=["V", "P"], &
                 spacecompo=[2_I4B, 1_I4B], timecompo=[1_I4B, 1_I4B], &
                 storagefmt=FMT_NODES)
CALL Initiate(obj=mat, nrow=n, ncol=n, idof=dof, jdof=dof)
DO ii = 1, tnodes
  CALL SetSparsity(obj=mat, row=ii, col=[1_I4B, 2_I4B, 3_I4B])
END DO
CALL SetSparsity(obj=mat)

DO jj = 1, n
  DO ii = 1, n
    CALL Set(obj=mat, irow=ii, icolumn=jj, VALUE=Entry(ii, jj))
  END DO
END DO

! Test 1: one entry by (node, ivar, idof); idof counts from 1 inside
! the variable: (P, idof 1) is global dof 3
! row (node 2, V, idof 2) = 5, column (node 1, P, idof 1) = 3
BLOCK
  REAL(DFP) :: VALUE

  VALUE = 0.0_DFP
  CALL GetValue(obj=mat, iNodeNum=2_I4B, jNodeNum=1_I4B, ivar=1_I4B, &
                jvar=2_I4B, iDOF=2_I4B, jDOF=1_I4B, VALUE=VALUE)
  CALL OK(ABS(VALUE - Entry(5, 3)) .LT. tol, "GetValue: (ivar, idof)")
END BLOCK

! Test 2: one entry by (node, ivar, spacecompo, timecompo)
! row (node 3, V, x) = 8, column (node 2, V, x) = 4
BLOCK
  REAL(DFP) :: VALUE

  VALUE = 0.0_DFP
  CALL GetValue(obj=mat, iNodeNum=3_I4B, jNodeNum=2_I4B, ivar=1_I4B, &
                jvar=1_I4B, ispacecompo=2_I4B, itimecompo=1_I4B, &
                jspacecompo=1_I4B, jtimecompo=1_I4B, VALUE=VALUE)
  CALL OK(ABS(VALUE - Entry(8, 4)) .LT. tol, &
          "GetValue: (ivar, spacecompo, timecompo)")
END BLOCK

! Test 3: block of all dofs of a variable on lists of nodes
! rows: V on nodes [1, 2] = [1, 2, 4, 5]; columns: P on node 3 = [9]
BLOCK
  REAL(DFP) :: VALUE(4, 1)
  INTEGER(I4B) :: nrow, ncol

  VALUE = 0.0_DFP
  CALL GetValue(obj=mat, iNodeNum=[1_I4B, 2_I4B], jNodeNum=[3_I4B], &
                ivar=1_I4B, jvar=2_I4B, VALUE=VALUE, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 1, "block (ivar): nrow, ncol")
  CALL OK(ALL(ABS(VALUE(:, 1) - [Entry(1, 9), Entry(2, 9), Entry(4, 9), &
                                 Entry(5, 9)]) .LT. tol), &
          "block (ivar): V on nodes [1, 2], P on node 3")
END BLOCK

! Test 4: block of one dof of a variable on lists of nodes
! rows: (V, idof 2) on nodes [1, 3] = [2, 8]
! columns: (V, idof 1) on nodes [2, 3] = [4, 7]
BLOCK
  REAL(DFP) :: VALUE(2, 2), expected(2, 2)
  INTEGER(I4B) :: nrow, ncol

  VALUE = 0.0_DFP
  CALL GetValue(obj=mat, iNodeNum=[1_I4B, 3_I4B], &
                jNodeNum=[2_I4B, 3_I4B], ivar=1_I4B, jvar=1_I4B, &
                iDOF=2_I4B, jDOF=1_I4B, VALUE=VALUE, nrow=nrow, ncol=ncol)
  expected = RESHAPE([Entry(2, 4), Entry(8, 4), Entry(2, 7), &
                      Entry(8, 7)], [2, 2])
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "block (idof): nrow, ncol")
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "block (idof): rows [2, 8], columns [4, 7]")
END BLOCK

! Test 5: block by (ivar, spacecompo, timecompo) on lists of nodes
! rows: P on nodes [2, 3] = [6, 9]; columns: (V, y) on node 1 = [2]
BLOCK
  REAL(DFP) :: VALUE(2, 1)
  INTEGER(I4B) :: nrow, ncol

  VALUE = 0.0_DFP
  CALL GetValue(obj=mat, iNodeNum=[2_I4B, 3_I4B], jNodeNum=[1_I4B], &
                ivar=2_I4B, jvar=1_I4B, ispacecompo=1_I4B, &
                itimecompo=1_I4B, jspacecompo=2_I4B, jtimecompo=1_I4B, &
                VALUE=VALUE, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 1, "block (spacecompo): nrow, ncol")
  CALL OK(ALL(ABS(VALUE(:, 1) - [Entry(6, 2), Entry(9, 2)]) .LT. tol), &
          "block (spacecompo): rows [6, 9], column 2")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Value stored at global row i and column j
PURE FUNCTION Entry(i, j) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: i
  INTEGER(I4B), INTENT(IN) :: j
  REAL(DFP) :: ans

  ans = REAL(10 * i + j, DFP)
END FUNCTION Entry

END PROGRAM main

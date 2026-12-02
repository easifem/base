!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Set entries by space and time components
!
! Description:
!   The matrix has 2 nodes and one space-time variable V with 2 space
!   components and 2 time components, so 4 dofs per node. The dof of
!   (spacecompo, timecompo) is spacecompo + (timecompo - 1) * 2.
!   The matrix stores the dofs in FMT_DOF: row (idof - 1) * 2 + node
!   (8 rows). Every entry is in the pattern.
!   The test checks Set with ivar, jvar and:
!   - one node, one space and one time component (obj_Set9),
!   - several nodes, one space and one time component (obj_Set12),
!   - several nodes and several time components (obj_Set13),
!   - several nodes and several space components (obj_Set14).

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Set
USE DOF_Method, ONLY: DOF_Initiate => Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: tnodes = 2, tsc = 2, ttc = 2, &
                           n = tnodes * tsc * ttc
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: mat

CALL InitiateDense(mat, n, n)
CALL DOF_Initiate(obj=mat%csr%idof, tNodes=[tnodes], names=["V"], &
                  spacecompo=[tsc], timecompo=[ttc], storageFMT=FMT_DOF)
CALL DOF_Initiate(obj=mat%csr%jdof, tNodes=[tnodes], names=["V"], &
                  spacecompo=[tsc], timecompo=[ttc], storageFMT=FMT_DOF)

! Test 1: one node, one space and one time component (obj_Set9)
BLOCK
  mat%A = 0.0_DFP
  CALL Set(obj=mat, iNodeNum=1, jNodeNum=2, ivar=1, jvar=1, &
           ispacecompo=2, itimecompo=1, jspacecompo=1, jtimecompo=2, &
           VALUE=5.0_DFP)
  CALL OK(ABS(Entry(mat, Loc(1, 2, 1), Loc(2, 1, 2)) - 5.0_DFP) &
          .LT. tol, "Set(obj, iNodeNum, jNodeNum, ivar, jvar, "// &
          "ispacecompo, itimecompo, jspacecompo, jtimecompo, value)")
  CALL OK(ABS(SUM(mat%A) - 5.0_DFP) .LT. tol, &
          "Set(obj, node, ..., spacecompo, timecompo, value): others")
END BLOCK

! Test 2: several nodes, one space and one time component (obj_Set12)
BLOCK
  LOGICAL(LGT) :: isok

  mat%A = 0.0_DFP
  CALL Set(obj=mat, iNodeNum=[1, 2], jNodeNum=[1], ivar=1, jvar=1, &
           ispacecompo=1, itimecompo=2, jspacecompo=2, jtimecompo=2, &
           VALUE=7.0_DFP)
  isok = ABS(Entry(mat, Loc(1, 1, 2), Loc(1, 2, 2)) - 7.0_DFP) .LT. tol &
     .AND. ABS(Entry(mat, Loc(2, 1, 2), Loc(1, 2, 2)) - 7.0_DFP) .LT. tol
  CALL OK(isok, "Set(obj, iNodeNum(:), jNodeNum(:), ivar, jvar, "// &
          "ispacecompo, itimecompo, jspacecompo, jtimecompo, value)")
  CALL OK(ABS(SUM(mat%A) - 14.0_DFP) .LT. tol, &
          "Set(obj, nodes(:), ..., spacecompo, timecompo, value): "// &
          "others")
END BLOCK

! Test 3: several nodes and several time components (obj_Set13)
BLOCK
  LOGICAL(LGT) :: isok

  mat%A = 0.0_DFP
  CALL Set(obj=mat, iNodeNum=[2], jNodeNum=[1], ivar=1, jvar=1, &
           ispacecompo=1, itimecompo=[1, 2], jspacecompo=1, &
           jtimecompo=[2], VALUE=8.0_DFP)
  isok = ABS(Entry(mat, Loc(2, 1, 1), Loc(1, 1, 2)) - 8.0_DFP) .LT. tol &
     .AND. ABS(Entry(mat, Loc(2, 1, 2), Loc(1, 1, 2)) - 8.0_DFP) .LT. tol
  CALL OK(isok, "Set(obj, iNodeNum(:), jNodeNum(:), ivar, jvar, "// &
          "ispacecompo, itimecompo(:), jspacecompo, jtimecompo(:), "// &
          "value)")
  CALL OK(ABS(SUM(mat%A) - 16.0_DFP) .LT. tol, &
          "Set(obj, nodes(:), ..., timecompo(:), value): others")
END BLOCK

! Test 4: several nodes and several space components (obj_Set14)
BLOCK
  LOGICAL(LGT) :: isok

  mat%A = 0.0_DFP
  CALL Set(obj=mat, iNodeNum=[1], jNodeNum=[2], ivar=1, jvar=1, &
           ispacecompo=[1, 2], itimecompo=1, jspacecompo=[2], &
           jtimecompo=2, VALUE=9.0_DFP)
  isok = ABS(Entry(mat, Loc(1, 1, 1), Loc(2, 2, 2)) - 9.0_DFP) .LT. tol &
     .AND. ABS(Entry(mat, Loc(1, 2, 1), Loc(2, 2, 2)) - 9.0_DFP) .LT. tol
  CALL OK(isok, "Set(obj, iNodeNum(:), jNodeNum(:), ivar, jvar, "// &
          "ispacecompo(:), itimecompo, jspacecompo(:), jtimecompo, "// &
          "value)")
  CALL OK(ABS(SUM(mat%A) - 18.0_DFP) .LT. tol, &
          "Set(obj, nodes(:), ..., spacecompo(:), value): others")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Row (or column) of (spacecompo, timecompo) at node inode in FMT_DOF
PURE FUNCTION Loc(inode, spacecompo, timecompo) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: inode
  INTEGER(I4B), INTENT(IN) :: spacecompo
  INTEGER(I4B), INTENT(IN) :: timecompo
  INTEGER(I4B) :: ans

  INTEGER(I4B) :: idof

  idof = spacecompo + (timecompo - 1) * tsc
  ans = (idof - 1) * tnodes + inode
END FUNCTION Loc

! Matrix with all nrow * ncol entries in the pattern, values zero
SUBROUTINE InitiateDense(obj, nrow, ncol)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: nrow
  INTEGER(I4B), INTENT(IN) :: ncol

  INTEGER(I4B) :: IA(nrow + 1), JA(nrow * ncol), ii, jj

  DO ii = 1, nrow + 1
    IA(ii) = (ii - 1) * ncol + 1
  END DO
  DO ii = 1, nrow
    DO jj = 1, ncol
      JA((ii - 1) * ncol + jj) = jj
    END DO
  END DO
  CALL Initiate(obj=obj, A=SPREAD(0.0_DFP, 1, nrow * ncol), IA=IA, &
                JA=JA, ncol=ncol)
END SUBROUTINE InitiateDense

! Value of entry (i, j); zero if (i, j) is not in the pattern
FUNCTION Entry(obj, i, j) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: i
  INTEGER(I4B), INTENT(IN) :: j
  REAL(DFP) :: ans

  INTEGER(I4B) :: kk

  ans = 0.0_DFP
  DO kk = obj%csr%IA(i), obj%csr%IA(i + 1) - 1
    IF (obj%csr%JA(kk) .EQ. j) ans = obj%A(kk)
  END DO
END FUNCTION Entry

END PROGRAM main

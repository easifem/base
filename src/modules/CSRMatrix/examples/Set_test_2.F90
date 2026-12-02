!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Set an element matrix in a matrix with two dofs per node
!
! Description:
!   The matrix has 3 nodes and one vector variable with 2 components,
!   so it has 6 rows and 6 columns. It stores the dofs in FMT_DOF:
!   row (idof - 1) * 3 + node. Every entry is in the pattern.
!   The test sets an element matrix given in FMT_NODES and in FMT_DOF
!   (obj_Set1), and one entry by node and dof (obj_Set4).

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Set
USE DOF_Method, ONLY: DOF_Initiate => Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: tnodes = 3, tdof = 2, n = tnodes * tdof
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: nodenum(2) = [1, 3]
!! nodes of the element
TYPE(CSRMatrix_) :: mat

CALL InitiateDense(mat, n, n)
CALL DOF_Initiate(obj=mat%csr%idof, tNodes=[tnodes], names=["U"], &
                  spacecompo=[tdof], timecompo=[1], storageFMT=FMT_DOF)
CALL DOF_Initiate(obj=mat%csr%jdof, tNodes=[tnodes], names=["U"], &
                  spacecompo=[tdof], timecompo=[1], storageFMT=FMT_DOF)

! Test 1: element matrix in FMT_NODES (obj_Set1)
! Row (a - 1) * tdof + i of the element matrix is dof i of node
! nodenum(a).
BLOCK
  REAL(DFP) :: VALUE(4, 4)

  mat%A = 0.0_DFP
  CALL FillValue(VALUE)
  CALL Set(obj=mat, nodenum=nodenum, VALUE=VALUE, storageFMT=FMT_NODES)

  CALL OK(IsElementSet(mat, VALUE, FMT_NODES), &
          "Set(obj, nodenum, value, FMT_NODES)")
  CALL OK(ABS(SUM(mat%A) - SUM(VALUE)) .LT. tol, &
          "Set(obj, nodenum, value, FMT_NODES): other entries")
END BLOCK

! Test 2: element matrix in FMT_DOF (obj_Set1)
! Row (i - 1) * 2 + a of the element matrix is dof i of node
! nodenum(a).
BLOCK
  REAL(DFP) :: VALUE(4, 4)

  mat%A = 0.0_DFP
  CALL FillValue(VALUE)
  CALL Set(obj=mat, nodenum=nodenum, VALUE=VALUE, storageFMT=FMT_DOF)

  CALL OK(IsElementSet(mat, VALUE, FMT_DOF), &
          "Set(obj, nodenum, value, FMT_DOF)")
  CALL OK(ABS(SUM(mat%A) - SUM(VALUE)) .LT. tol, &
          "Set(obj, nodenum, value, FMT_DOF): other entries")
END BLOCK

! Test 3: one entry by node number and dof (obj_Set4)
BLOCK
  mat%A = 0.0_DFP
  CALL Set(obj=mat, iNodeNum=2, jNodeNum=3, iDOF=2, jDOF=1, &
           VALUE=-1.0_DFP)
  CALL OK(ABS(Entry(mat, Loc(2, 2), Loc(3, 1)) + 1.0_DFP) .LT. tol, &
          "Set(obj, iNodeNum, jNodeNum, iDOF, jDOF, value)")
  CALL OK(ABS(SUM(mat%A) + 1.0_DFP) .LT. tol, &
          "Set(obj, iNodeNum, jNodeNum, iDOF, jDOF, value): others")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Row (or column) of dof idof of node inode in FMT_DOF
PURE FUNCTION Loc(inode, idof) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: inode
  INTEGER(I4B), INTENT(IN) :: idof
  INTEGER(I4B) :: ans

  ans = (idof - 1) * tnodes + inode
END FUNCTION Loc

! True if every entry of the element matrix is at its place in obj.
! fmt is the storage format of the element matrix.
FUNCTION IsElementSet(obj, VALUE, fmt) RESULT(isok)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: VALUE(:, :)
  INTEGER(I4B), INTENT(IN) :: fmt
  LOGICAL(LGT) :: isok

  INTEGER(I4B) :: r, c, gr(4), gc(4)
  !! gr(r) and gc(c): row and column in obj of element row r, col c

  CALL ElementLoc(fmt, gr)
  gc = gr
  isok = .TRUE.
  DO c = 1, 4
    DO r = 1, 4
      isok = isok .AND. &
             ABS(Entry(obj, gr(r), gc(c)) - VALUE(r, c)) .LT. tol
    END DO
  END DO
END FUNCTION IsElementSet

! Row in the matrix of each row of the element matrix
! FMT_NODES: element row (a - 1) * tdof + i is dof i of node a
! FMT_DOF: element row (i - 1) * 2 + a is dof i of node a
SUBROUTINE ElementLoc(fmt, ans)
  INTEGER(I4B), INTENT(IN) :: fmt
  INTEGER(I4B), INTENT(OUT) :: ans(4)

  INTEGER(I4B) :: a, i, k

  DO a = 1, 2
    DO i = 1, tdof
      k = MERGE((a - 1) * tdof + i, (i - 1) * 2 + a, fmt .EQ. FMT_NODES)
      ans(k) = Loc(nodenum(a), i)
    END DO
  END DO
END SUBROUTINE ElementLoc

! Element matrix with distinct entries: value(r, c) = 10 * r + c
SUBROUTINE FillValue(VALUE)
  REAL(DFP), INTENT(OUT) :: VALUE(4, 4)

  INTEGER(I4B) :: k

  VALUE = 10.0_DFP * SPREAD([(REAL(k, DFP), k=1, 4)], 2, 4) &
          + SPREAD([(REAL(k, DFP), k=1, 4)], 1, 4)
END SUBROUTINE FillValue

! Matrix with all nrow * ncol entries in the pattern, values zero
SUBROUTINE InitiateDense(obj, nrow, ncol)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: nrow
  INTEGER(I4B), INTENT(IN) :: ncol

  INTEGER(I4B) :: IA(nrow + 1), JA(nrow * ncol), ii, jj

  IA = [((ii - 1) * ncol + 1, ii=1, nrow + 1)]
  JA = [((jj, jj=1, ncol), ii=1, nrow)]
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

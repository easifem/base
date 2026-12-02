!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Set entries by physical variable and dof
!
! Description:
!   The matrix has 3 nodes and two physical variables: a vector U with
!   2 components (ivar = 1) and a scalar P (ivar = 2). It stores the
!   dofs in FMT_DOF, so the rows are U1 at nodes 1-3, U2 at nodes 1-3,
!   then P at nodes 1-3 (9 rows). Every entry is in the pattern.
!   The test checks Set with ivar, jvar and:
!   - one node and one dof each (obj_Set7),
!   - several nodes, one dof each, one scalar (obj_Set11),
!   - several nodes, one dof each, a matrix of values (obj_Set8),
!   - several nodes, all dofs, one scalar (obj_Set10),
!   - several nodes, all dofs, a matrix of values (obj_Set6).

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Set
USE DOF_Method, ONLY: DOF_Initiate => Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: tnodes = 3, n = 3 * tnodes
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: mat

CALL InitiateDense(mat, n, n)
CALL DOF_Initiate(obj=mat%csr%idof, tNodes=[tnodes, tnodes], &
                  names=["U", "P"], spacecompo=[2, -1], &
                  timecompo=[1, 1], storageFMT=FMT_DOF)
CALL DOF_Initiate(obj=mat%csr%jdof, tNodes=[tnodes, tnodes], &
                  names=["U", "P"], spacecompo=[2, -1], &
                  timecompo=[1, 1], storageFMT=FMT_DOF)

! Test 1: one node and one dof of each variable (obj_Set7)
BLOCK
  mat%A = 0.0_DFP
  CALL Set(obj=mat, iNodeNum=2, jNodeNum=3, ivar=1, jvar=2, iDOF=2, &
           jDOF=1, VALUE=4.0_DFP)
  CALL OK(ABS(Entry(mat, Loc(1, 2, 2), Loc(2, 1, 3)) - 4.0_DFP) &
          .LT. tol, "Set(obj, iNodeNum, jNodeNum, ivar, jvar, iDOF, "// &
          "jDOF, value)")
  CALL OK(ABS(SUM(mat%A) - 4.0_DFP) .LT. tol, &
          "Set(obj, ..., ivar, jvar, iDOF, jDOF, value): others")
END BLOCK

! Test 2: several nodes, one dof each, one scalar (obj_Set11)
BLOCK
  REAL(DFP) :: got(2)

  mat%A = 0.0_DFP
  CALL Set(obj=mat, iNodeNum=[1, 2], jNodeNum=[3], ivar=1, jvar=1, &
           iDOF=1, jDOF=2, VALUE=6.0_DFP)
  got = Entries(mat, [Loc(1, 1, 1), Loc(1, 1, 2)], &
                [Loc(1, 2, 3), Loc(1, 2, 3)])
  CALL OK(ALL(ABS(got - 6.0_DFP) .LT. tol), &
          "Set(obj, iNodeNum(:), jNodeNum(:), ivar, jvar, "// &
          "iDOF, jDOF, value)")
  CALL OK(ABS(SUM(mat%A) - 12.0_DFP) .LT. tol, &
          "Set(obj, nodes(:), ivar, jvar, iDOF, jDOF, value): others")
END BLOCK

! Test 3: several nodes, one dof each, a matrix of values (obj_Set8)
BLOCK
  REAL(DFP) :: VALUE(2, 1), got(2)

  mat%A = 0.0_DFP
  VALUE(:, 1) = [11.0_DFP, 12.0_DFP]
  CALL Set(obj=mat, iNodeNum=[1, 3], jNodeNum=[2], ivar=2, jvar=1, &
           iDOF=1, jDOF=1, VALUE=VALUE)
  got = Entries(mat, [Loc(2, 1, 1), Loc(2, 1, 3)], &
                [Loc(1, 1, 2), Loc(1, 1, 2)])
  CALL OK(ALL(ABS(got - VALUE(:, 1)) .LT. tol), &
          "Set(obj, iNodeNum(:), jNodeNum(:), ivar, jvar, "// &
          "iDOF, jDOF, value(:,:))")
  CALL OK(ABS(SUM(mat%A) - 23.0_DFP) .LT. tol, &
          "Set(obj, nodes(:), ivar, jvar, iDOF, jDOF, value(:,:)): "// &
          "others")
END BLOCK

! Test 4: several nodes, all dofs of the variables, one scalar
! (obj_Set10)
BLOCK
  REAL(DFP) :: got(4)

  mat%A = 0.0_DFP
  CALL Set(obj=mat, iNodeNum=[2], jNodeNum=[1, 2], ivar=2, jvar=1, &
           VALUE=3.0_DFP)
  ! row: P at node 2; columns: U1 and U2 at nodes 1 and 2
  got = Entries(mat, SPREAD(Loc(2, 1, 2), 1, 4), &
                [Loc(1, 1, 1), Loc(1, 1, 2), Loc(1, 2, 1), Loc(1, 2, 2)])
  CALL OK(ALL(ABS(got - 3.0_DFP) .LT. tol), &
          "Set(obj, iNodeNum(:), jNodeNum(:), ivar, jvar, value)")
  CALL OK(ABS(SUM(mat%A) - 12.0_DFP) .LT. tol, &
          "Set(obj, nodes(:), ivar, jvar, value): others")
END BLOCK

! Test 5: several nodes, all dofs of the variables, a matrix of values
! (obj_Set6). The rows of value follow the storage format of the
! matrix (FMT_DOF): U1 at nodes 1 and 2, then U2 at nodes 1 and 2.
BLOCK
  REAL(DFP) :: VALUE(4, 1), got(4)

  mat%A = 0.0_DFP
  VALUE(:, 1) = [21.0_DFP, 22.0_DFP, 23.0_DFP, 24.0_DFP]
  CALL Set(obj=mat, iNodeNum=[1, 2], jNodeNum=[3], ivar=1, jvar=2, &
           VALUE=VALUE)
  got = Entries(mat, &
                [Loc(1, 1, 1), Loc(1, 1, 2), Loc(1, 2, 1), Loc(1, 2, 2)], &
                SPREAD(Loc(2, 1, 3), 1, 4))
  CALL OK(ALL(ABS(got - VALUE(:, 1)) .LT. tol), &
          "Set(obj, iNodeNum(:), jNodeNum(:), ivar, jvar, value(:,:))")
  CALL OK(ABS(SUM(mat%A) - 90.0_DFP) .LT. tol, &
          "Set(obj, nodes(:), ivar, jvar, value(:,:)): others")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Row (or column) of local dof idof of variable ivar at node inode,
! in FMT_DOF: U1 = rows 1-3, U2 = rows 4-6, P = rows 7-9
PURE FUNCTION Loc(ivar, idof, inode) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: ivar
  INTEGER(I4B), INTENT(IN) :: idof
  INTEGER(I4B), INTENT(IN) :: inode
  INTEGER(I4B) :: ans

  IF (ivar .EQ. 1) THEN
    ans = (idof - 1) * tnodes + inode
  ELSE
    ans = 2 * tnodes + inode
  END IF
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

! Values of entries (rows(k), cols(k)), k = 1, ..., SIZE(rows)
FUNCTION Entries(obj, rows, cols) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: rows(:)
  INTEGER(I4B), INTENT(IN) :: cols(:)
  REAL(DFP) :: ans(SIZE(rows))

  INTEGER(I4B) :: kk

  DO kk = 1, SIZE(rows)
    ans(kk) = Entry(obj, rows(kk), cols(kk))
  END DO
END FUNCTION Entries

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

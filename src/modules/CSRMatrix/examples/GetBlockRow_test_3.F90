!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetBlockRow with lists of nodes or components
! (csrMat_getBlockRow5 to csrMat_getBlockRow8)
!
! Description:
!   The matrix is a dense 10 x 10 matrix, A(i, j) = 100 i + j, stored
!   in CSR format. Rows and columns use the same DOF_ object with two
!   physical variables in FMT_DOF: U (2 space and 2 time components,
!   2 nodes) and P (scalar, 2 nodes). The local dof of U is
!   spacecompo + (timecompo - 1) * 2, and the row of dof k of U at
!   node m is 2 (k - 1) + m.
!   When nodenum, spacecompo or timecompo is a list, several rows are
!   selected. With addContribution, the block rows of all selected
!   rows are summed into value.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetBlockRow
USE CSRMatrix_Method, ONLY: Initiate
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 10
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(CSRMatrix_) :: mat
REAL(DFP) :: VALUE(n), expected(n)

CALL InitiateMat(mat)

! Test 1: node 1, spacecompo 2, timecompo [1, 2] are local dofs 2
! and 4, rows 3 and 7 (csrMat_getBlockRow5)
BLOCK
  VALUE = 0.0_DFP
  CALL GetBlockRow(obj=mat, ivar=1, jvar=1, nodenum=1, spacecompo=2, &
                   timecompo=[1, 2], VALUE=VALUE, &
                   addContribution=.TRUE._LGT)
  expected = BlockRow(3, 1) + BlockRow(7, 1)
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "GetBlockRow5: rows 3 and 7, jvar 1")
END BLOCK

! Test 2: node 2, spacecompo [1, 2], timecompo 1 are local dofs 1
! and 2, rows 2 and 4 (csrMat_getBlockRow6)
BLOCK
  VALUE = 0.0_DFP
  CALL GetBlockRow(obj=mat, ivar=1, jvar=2, nodenum=2, &
                   spacecompo=[1, 2], timecompo=1, VALUE=VALUE, &
                   addContribution=.TRUE._LGT)
  expected = BlockRow(2, 2) + BlockRow(4, 2)
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "GetBlockRow6: rows 2 and 4, jvar 2")
END BLOCK

! Test 3: nodes [1, 2], spacecompo 1, timecompo [1, 2] are local dofs
! 1 and 3, rows 1, 5, 2 and 6 (csrMat_getBlockRow7)
BLOCK
  VALUE = 0.0_DFP
  CALL GetBlockRow(obj=mat, ivar=1, jvar=1, nodenum=[1, 2], &
                   spacecompo=1, timecompo=[1, 2], VALUE=VALUE, &
                   addContribution=.TRUE._LGT)
  expected = BlockRow(1, 1) + BlockRow(5, 1) + BlockRow(2, 1) &
             + BlockRow(6, 1)
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "GetBlockRow7: rows 1, 5, 2 and 6, jvar 1")
END BLOCK

! Test 4: nodes [1, 2], spacecompo [1, 2], timecompo 2 are local
! dofs 3 and 4, rows 5, 7, 6 and 8 (csrMat_getBlockRow8), scale 2
BLOCK
  VALUE = 1.0_DFP
  CALL GetBlockRow(obj=mat, ivar=1, jvar=2, nodenum=[1, 2], &
                   spacecompo=[1, 2], timecompo=2, VALUE=VALUE, &
                   scale=2.0_DFP, addContribution=.TRUE._LGT)
  expected = 1.0_DFP + 2.0_DFP * (BlockRow(5, 2) + BlockRow(7, 2) &
                                  + BlockRow(6, 2) + BlockRow(8, 2))
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "GetBlockRow8: rows 5, 7, 6 and 8, jvar 2, scale 2")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Dense matrix A(i, j) = 100 i + j in CSR format, with the DOF_ of
! U (2 space, 2 time components) and P (scalar), 2 nodes each
SUBROUTINE InitiateMat(obj)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj

  REAL(DFP) :: A(n * n)
  INTEGER(I4B) :: IA(n + 1), JA(n * n), ii, jj, nnz

  nnz = 0
  IA(1) = 1
  DO ii = 1, n
    DO jj = 1, n
      nnz = nnz + 1
      A(nnz) = Entry(ii, jj)
      JA(nnz) = jj
    END DO
    IA(ii + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A, IA=IA, JA=JA, ncol=n)

  CALL Initiate(obj=obj%csr%idof, tNodes=[2, 2], names=["U", "P"], &
                spacecompo=[2, -1], timecompo=[2, 1], storagefmt=FMT_DOF)
  CALL Initiate(obj=obj%csr%jdof, tNodes=[2, 2], names=["U", "P"], &
                spacecompo=[2, -1], timecompo=[2, 1], storagefmt=FMT_DOF)
END SUBROUTINE InitiateMat

! Entry (i, j) of the dense matrix
PURE FUNCTION Entry(ii, jj) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: ii
  INTEGER(I4B), INTENT(IN) :: jj
  REAL(DFP) :: ans

  ans = REAL(100 * ii + jj, DFP)
END FUNCTION Entry

! Row irow of the dense matrix, kept only in the columns of jvar
! (U: columns 1 to 8, P: columns 9 and 10)
PURE FUNCTION BlockRow(irow, jvar) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: irow
  INTEGER(I4B), INTENT(IN) :: jvar
  REAL(DFP) :: ans(n)

  INTEGER(I4B) :: jj, col1, col2

  IF (jvar .EQ. 1) THEN
    col1 = 1
    col2 = 8
  ELSE
    col1 = 9
    col2 = 10
  END IF

  ans = 0.0_DFP
  DO jj = col1, col2
    ans(jj) = Entry(irow, jj)
  END DO
END FUNCTION BlockRow

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetBlockRow with a global row number (csrMat_getBlockRow1,
! csrMat_getBlockRow1b)
!
! Description:
!   The matrix is a dense 10 x 10 matrix, A(i, j) = 100 i + j, stored
!   in CSR format. Rows and columns use the same DOF_ object with two
!   physical variables in FMT_DOF: U (2 space and 2 time components,
!   2 nodes, rows 1 to 8) and P (scalar, 2 nodes, rows 9 and 10).
!   GetBlockRow returns the entries of one row that lie in the
!   columns of the block column jvar. The other entries of value are
!   zero. With addContribution, scale times these entries is added to
!   value. With a list of rows and addContribution, the rows are
!   summed.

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

! Test 1: row 3, block column 1 (U columns 1 to 8)
BLOCK
  VALUE = -1.0_DFP
  CALL GetBlockRow(obj=mat, jvar=1, irow=3, VALUE=VALUE)
  expected = BlockRow(3, 1)
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "GetBlockRow1: row 3, jvar 1")
END BLOCK

! Test 2: row 3, block column 2 (P columns 9 and 10)
BLOCK
  VALUE = -1.0_DFP
  CALL GetBlockRow(obj=mat, jvar=2, irow=3, VALUE=VALUE)
  expected = BlockRow(3, 2)
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "GetBlockRow1: row 3, jvar 2")
END BLOCK

! Test 3: addContribution with scale adds 2 times the block row
BLOCK
  VALUE = 1.0_DFP
  CALL GetBlockRow(obj=mat, jvar=1, irow=9, VALUE=VALUE, &
                   scale=2.0_DFP, addContribution=.TRUE._LGT)
  expected = 1.0_DFP + 2.0_DFP * BlockRow(9, 1)
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "GetBlockRow1: addContribution, scale 2")
END BLOCK

! Test 4: list with one row (csrMat_getBlockRow1b)
BLOCK
  VALUE = -1.0_DFP
  CALL GetBlockRow(obj=mat, jvar=2, irow=[6], VALUE=VALUE)
  expected = BlockRow(6, 2)
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "GetBlockRow1b: rows [6], jvar 2")
END BLOCK

! Test 5: list of rows with addContribution gives the sum of the rows
BLOCK
  VALUE = 0.0_DFP
  CALL GetBlockRow(obj=mat, jvar=1, irow=[3, 6], VALUE=VALUE, &
                   addContribution=.TRUE._LGT)
  expected = BlockRow(3, 1) + BlockRow(6, 1)
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "GetBlockRow1b: rows [3, 6], jvar 1, addContribution")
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

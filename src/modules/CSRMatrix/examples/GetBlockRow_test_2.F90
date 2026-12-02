!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetBlockRow with a node and a degree of freedom
! (csrMat_getBlockRow2, csrMat_getBlockRow3, csrMat_getBlockRow4)
!
! Description:
!   The matrix is a dense 10 x 10 matrix, A(i, j) = 100 i + j, stored
!   in CSR format. Rows and columns use the same DOF_ object with two
!   physical variables in FMT_DOF: U (2 space and 2 time components,
!   2 nodes) and P (scalar, 2 nodes). The local dof of U is
!   spacecompo + (timecompo - 1) * 2, and the row of dof k of U at
!   node m is 2 (k - 1) + m. The rows of P are 9 and 10.
!   The row is given by (nodenum, global idof), by (ivar, nodenum,
!   local idof), or by (ivar, nodenum, spacecompo, timecompo).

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

! Test 1: node 2 of global dof 2 is row 4 (csrMat_getBlockRow2)
BLOCK
  VALUE = -1.0_DFP
  CALL GetBlockRow(obj=mat, jvar=1, nodenum=2, idof=2, VALUE=VALUE)
  expected = BlockRow(4, 1)
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "GetBlockRow2: nodenum 2, idof 2, jvar 1")
END BLOCK

! Test 2: addContribution with scale (csrMat_getBlockRow2)
BLOCK
  VALUE = 1.0_DFP
  CALL GetBlockRow(obj=mat, jvar=2, nodenum=2, idof=2, VALUE=VALUE, &
                   scale=0.5_DFP, addContribution=.TRUE._LGT)
  expected = 1.0_DFP + 0.5_DFP * BlockRow(4, 2)
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "GetBlockRow2: addContribution, scale 0.5")
END BLOCK

! Test 3: node 1 of variable P is row 9 (csrMat_getBlockRow3)
BLOCK
  VALUE = -1.0_DFP
  CALL GetBlockRow(obj=mat, ivar=2, jvar=1, nodenum=1, idof=1, &
                   VALUE=VALUE)
  expected = BlockRow(9, 1)
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "GetBlockRow3: ivar 2, nodenum 1, idof 1, jvar 1")
END BLOCK

! Test 4: U, node 2, spacecompo 1, timecompo 2 is local dof 3, row 6
! (csrMat_getBlockRow4)
BLOCK
  VALUE = -1.0_DFP
  CALL GetBlockRow(obj=mat, ivar=1, jvar=2, nodenum=2, spacecompo=1, &
                   timecompo=2, VALUE=VALUE)
  expected = BlockRow(6, 2)
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "GetBlockRow4: ivar 1, nodenum 2, spacecompo 1, timecompo 2")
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

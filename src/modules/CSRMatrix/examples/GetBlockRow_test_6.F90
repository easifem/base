!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: GetBlockRow with addContribution = .FALSE. overwrites VALUE
!
! Description:
!   Regression test for issue #733. csrMat_getBlockRow1 and
!   csrMat_getBlockRow1b used to test only whether addContribution is
!   present. So addContribution = .FALSE. added the block row to VALUE.
!   Now .FALSE. works as an absent argument: VALUE is overwritten.
!
!   The matrix is a dense 10 x 10 matrix, A(i, j) = 100 i + j. Rows
!   and columns use the same DOF_ object in FMT_DOF: U (2 space and 2
!   time components, 2 nodes, columns 1 to 8) and P (scalar, 2 nodes,
!   columns 9 and 10).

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

! Test 1: one row, addContribution = .FALSE. (csrMat_getBlockRow1)
BLOCK
  VALUE = 1.0_DFP
  CALL GetBlockRow(obj=mat, jvar=1, irow=3, VALUE=VALUE, &
                   addContribution=.FALSE._LGT)
  expected = BlockRow(3, 1)
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "GetBlockRow1: addContribution = .FALSE.")
END BLOCK

! Test 2: two rows, addContribution = .FALSE. (csrMat_getBlockRow1b)
BLOCK
  VALUE = 1.0_DFP
  CALL GetBlockRow(obj=mat, jvar=2, irow=[3, 6], VALUE=VALUE, &
                   addContribution=.FALSE._LGT)
  expected = BlockRow(3, 2) + BlockRow(6, 2)
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "GetBlockRow1b: addContribution = .FALSE.")
END BLOCK

! Test 3: addContribution = .TRUE. still adds scale * block row
BLOCK
  VALUE = 1.0_DFP
  CALL GetBlockRow(obj=mat, jvar=1, irow=3, VALUE=VALUE, &
                   scale=2.0_DFP, addContribution=.TRUE._LGT)
  expected = 1.0_DFP + 2.0_DFP * BlockRow(3, 1)
  CALL OK(ALL(ABS(VALUE - expected) .LT. tol), &
          "GetBlockRow1: addContribution = .TRUE.")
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
      A(nnz) = REAL(100 * ii + jj, DFP)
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
    ans(jj) = REAL(100 * irow + jj, DFP)
  END DO
END FUNCTION BlockRow

END PROGRAM main

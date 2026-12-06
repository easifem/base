!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: SetBlockRow selects entries by column, not by storage position
!
! Description:
!   The matrix has 6 rows and 6 columns. Rows and columns use the same
!   DOF object in FMT_DOF format with two physical variables:
!   U (2 space components, 2 nodes) gives columns 1 to 4,
!   P (scalar, 2 nodes) gives columns 5 and 6.
!
!   Row 1 stores only columns 2, 5 and 6, at positions 1, 2 and 3.
!   These positions lie inside the column range of U (1 to 4), but only
!   column 2 belongs to U. SetBlockRow with jvar = 1 must change only
!   the entry in column 2.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: DOF_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetBlockRow
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 6
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: mat

CALL InitiateBlockMatrix(mat)

! Test 1: scalar value, columns of U (jvar = 1) in row 1
BLOCK
  REAL(DFP) :: expected(n, n)

  mat%A = 0.0_DFP
  CALL SetBlockRow(obj=mat, jvar=1, irow=1, VALUE=7.0_DFP)

  expected = 0.0_DFP
  expected(1, 2) = 7.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetBlockRow1: only column 2 of row 1 changes")
END BLOCK

! Test 2: row vector, columns of U (jvar = 1) in row 1
BLOCK
  REAL(DFP) :: expected(n, n), rowval(n)

  rowval = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]
  mat%A = 0.0_DFP
  CALL SetBlockRow(obj=mat, jvar=1, irow=1, VALUE=rowval)

  expected = 0.0_DFP
  expected(1, 2) = rowval(2)
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetBlockRow2: only column 2 of row 1 changes")
END BLOCK

! Test 3: scalar value, columns of P (jvar = 2) in row 1
BLOCK
  REAL(DFP) :: expected(n, n)

  mat%A = 0.0_DFP
  CALL SetBlockRow(obj=mat, jvar=2, irow=1, VALUE=-3.0_DFP)

  expected = 0.0_DFP
  expected(1, 5:6) = -3.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetBlockRow1: columns 5 and 6 of row 1 change")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! 6 x 6 matrix with zero values; row 1 stores columns 2, 5, 6 and the
! other rows are dense; rows and columns use two physical variables
SUBROUTINE InitiateBlockMatrix(obj)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj

  TYPE(DOF_) :: dofobj
  INTEGER(I4B) :: IA(n + 1), JA(n * n), ii, jj, nnz

  nnz = 0
  IA(1) = 1
  DO ii = 1, n
    DO jj = 1, n
      IF (ii .NE. 1 .OR. jj .EQ. 2 .OR. jj .GE. 5) THEN
        nnz = nnz + 1
        JA(nnz) = jj
      END IF
    END DO
    IA(ii + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=[(0.0_DFP, ii=1, nnz)], IA=IA, &
                JA=JA(1:nnz))

  CALL Initiate(obj=dofobj, tNodes=[2, 2], names=["U", "P"], &
                spacecompo=[2, -1], timecompo=[1, 1], &
                storagefmt=FMT_DOF)
  obj%csr%idof = dofobj
  obj%csr%jdof = dofobj
END SUBROUTINE InitiateBlockMatrix

! Dense copy of a CSR matrix, entries outside the pattern are zero
FUNCTION ToDense(obj) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  REAL(DFP) :: ans(n, n)

  INTEGER(I4B) :: ii, kk

  ans = 0.0_DFP
  DO ii = 1, n
    DO kk = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
      ans(ii, obj%csr%JA(kk)) = obj%A(kk)
    END DO
  END DO
END FUNCTION ToDense

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: SetBlockColumn with a global column number (icolumn)
!
! Description:
!   The matrix has 6 rows and 6 columns. Rows and columns use the same
!   DOF object in FMT_DOF format with two physical variables:
!   U (2 space components, 2 nodes) gives rows 1 to 4,
!   P (scalar, 2 nodes) gives rows 5 and 6.
!   The pattern is dense except the entry (2, 3), which is not stored.
!
!   SetBlockColumn(obj, ivar, icolumn, VALUE) sets the stored entries of
!   column icolumn in the rows of variable ivar. Entries that are not
!   in the pattern are skipped. With a vector VALUE, row ii gets
!   VALUE(ii), where ii is the global row number.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: DOF_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetBlockColumn
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 6
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: mat
REAL(DFP) :: expected(n, n)

CALL InitiateBlockMatrix(mat)
expected = 0.0_DFP

! Test 1: scalar value in the rows of U (SetBlockColumn1)
BLOCK
  CALL SetBlockColumn(obj=mat, ivar=1, icolumn=3, VALUE=7.0_DFP)
  expected(1, 3) = 7.0_DFP
  expected(3, 3) = 7.0_DFP
  expected(4, 3) = 7.0_DFP
  ! (2, 3) is not in the pattern, so it stays zero
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetBlockColumn1: ivar=1, icolumn=3")
  CALL OK(mat%csr%nnz .EQ. n * n - 1, &
          "SetBlockColumn1: the pattern is not changed")
END BLOCK

! Test 2: scalar value in the rows of P (SetBlockColumn1)
BLOCK
  CALL SetBlockColumn(obj=mat, ivar=2, icolumn=1, VALUE=-2.0_DFP)
  expected(5:6, 1) = -2.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetBlockColumn1: ivar=2, icolumn=1")
END BLOCK

! Test 3: vector value in the rows of P (SetBlockColumn2)
BLOCK
  REAL(DFP) :: val(n)
  val = [10.0_DFP, 20.0_DFP, 30.0_DFP, 40.0_DFP, 50.0_DFP, 60.0_DFP]
  CALL SetBlockColumn(obj=mat, ivar=2, icolumn=2, VALUE=val)
  ! row ii of the block gets val(ii), ii is the global row number
  expected(5, 2) = 50.0_DFP
  expected(6, 2) = 60.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetBlockColumn2: ivar=2, icolumn=2")
END BLOCK

! Test 4: vector value in the rows of U (SetBlockColumn2)
BLOCK
  REAL(DFP) :: val(n)
  val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]
  CALL SetBlockColumn(obj=mat, ivar=1, icolumn=3, VALUE=val)
  expected(1, 3) = 1.0_DFP
  expected(3, 3) = 3.0_DFP
  expected(4, 3) = 4.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetBlockColumn2: ivar=1, icolumn=3, (2, 3) skipped")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! 6 x 6 matrix with zero values, dense pattern without (2, 3),
! rows and columns with two physical variables in FMT_DOF format
SUBROUTINE InitiateBlockMatrix(obj)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj

  TYPE(DOF_) :: dofobj
  INTEGER(I4B) :: IA(n + 1), JA(n * n), ii, jj, nnz

  nnz = 0
  IA(1) = 1
  DO ii = 1, n
    DO jj = 1, n
      IF (ii .NE. 2 .OR. jj .NE. 3) THEN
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

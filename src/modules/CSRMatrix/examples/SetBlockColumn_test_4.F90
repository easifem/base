!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: SetBlockColumn with a vector value on a wide matrix
!
! Description:
!   The matrix has 6 rows and 8 columns, with a dense pattern.
!   Rows use a DOF object in FMT_DOF format with two physical variables:
!   U (2 space components, 2 nodes) gives rows 1 to 4,
!   P (scalar, 2 nodes) gives rows 5 and 6.
!
!   SetBlockColumn(obj, ivar, icolumn, VALUE) with a vector VALUE gives
!   row ii the value VALUE(ii), where ii is the global row number. So
!   SIZE(VALUE) equal to the number of rows (6) is valid, even though
!   the matrix has more columns (8).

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

INTEGER(I4B), PARAMETER :: nrow = 6, ncol = 8
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: mat
REAL(DFP) :: expected(nrow, ncol)

CALL InitiateWideMatrix(mat)
expected = 0.0_DFP

! Test 1: SIZE(VALUE) equals nrow, which is less than ncol
BLOCK
  REAL(DFP) :: val(nrow)
  val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]
  CALL SetBlockColumn(obj=mat, ivar=2, icolumn=7, VALUE=val)
  ! rows of P are 5 and 6, they get val(5) and val(6)
  expected(5, 7) = 5.0_DFP
  expected(6, 7) = 6.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetBlockColumn2: SIZE(VALUE) = nrow < ncol is accepted")
END BLOCK

! Test 2: rows of U, column 8
BLOCK
  REAL(DFP) :: val(nrow)
  val = [-1.0_DFP, -2.0_DFP, -3.0_DFP, -4.0_DFP, -5.0_DFP, -6.0_DFP]
  CALL SetBlockColumn(obj=mat, ivar=1, icolumn=8, VALUE=val)
  expected(1:4, 8) = val(1:4)
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetBlockColumn2: ivar=1, icolumn=8")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! 6 x 8 matrix with zero values and a dense pattern,
! rows with two physical variables in FMT_DOF format
SUBROUTINE InitiateWideMatrix(obj)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj

  TYPE(DOF_) :: idofobj, jdofobj
  INTEGER(I4B) :: IA(nrow + 1), JA(nrow * ncol), ii, jj, nnz

  nnz = 0
  IA(1) = 1
  DO ii = 1, nrow
    DO jj = 1, ncol
      nnz = nnz + 1
      JA(nnz) = jj
    END DO
    IA(ii + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=[(0.0_DFP, ii=1, nnz)], IA=IA, &
                JA=JA(1:nnz), ncol=ncol)

  CALL Initiate(obj=idofobj, tNodes=[2, 2], names=["U", "P"], &
                spacecompo=[2, -1], timecompo=[1, 1], &
                storagefmt=FMT_DOF)
  CALL Initiate(obj=jdofobj, tNodes=[2, 2], names=["V", "Q"], &
                spacecompo=[3, -1], timecompo=[1, 1], &
                storagefmt=FMT_DOF)
  obj%csr%idof = idofobj
  obj%csr%jdof = jdofobj
END SUBROUTINE InitiateWideMatrix

! Dense copy of a CSR matrix, entries outside the pattern are zero
FUNCTION ToDense(obj) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  REAL(DFP) :: ans(nrow, ncol)

  INTEGER(I4B) :: ii, kk

  ans = 0.0_DFP
  DO ii = 1, nrow
    DO kk = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
      ans(ii, obj%csr%JA(kk)) = obj%A(kk)
    END DO
  END DO
END FUNCTION ToDense

END PROGRAM main

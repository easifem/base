!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: SetBlockColumn with a column given by jvar, nodenum and idof
!
! Description:
!   The matrix has 6 rows and 6 columns. Rows and columns use the same
!   DOF object in FMT_DOF format with two physical variables:
!   U (2 space components, 2 nodes) gives rows and columns 1 to 4,
!   P (scalar, 2 nodes) gives rows and columns 5 and 6.
!
!   SetBlockColumn(obj, ivar, jvar, nodenum, idof, VALUE) finds the
!   column of node nodenum and local degree of freedom idof of
!   variable jvar. Then it sets this column in the rows of variable
!   ivar. With a vector VALUE, row ii gets VALUE(ii), where ii is the
!   global row number.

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

! Test 1: scalar value (SetBlockColumn3)
BLOCK
  ! node 2, idof 1 of P is column 6
  CALL SetBlockColumn(obj=mat, ivar=1, jvar=2, nodenum=2, idof=1, &
                      VALUE=3.0_DFP)
  expected(1:4, 6) = 3.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetBlockColumn3: ivar=1, jvar=2, nodenum=2, idof=1")
END BLOCK

! Test 2: scalar value, block of U and U (SetBlockColumn3)
BLOCK
  ! node 1, idof 2 of U is column 3
  CALL SetBlockColumn(obj=mat, ivar=1, jvar=1, nodenum=1, idof=2, &
                      VALUE=-1.0_DFP)
  expected(1:4, 3) = -1.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetBlockColumn3: ivar=1, jvar=1, nodenum=1, idof=2")
END BLOCK

! Test 3: vector value (SetBlockColumn4)
BLOCK
  REAL(DFP) :: val(n)
  val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]
  ! node 1, idof 2 of U is column 3; rows of P are 5 and 6
  CALL SetBlockColumn(obj=mat, ivar=2, jvar=1, nodenum=1, idof=2, &
                      VALUE=val)
  expected(5, 3) = 5.0_DFP
  expected(6, 3) = 6.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetBlockColumn4: ivar=2, jvar=1, nodenum=1, idof=2")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! 6 x 6 matrix with zero values and a dense pattern,
! rows and columns with two physical variables in FMT_DOF format
SUBROUTINE InitiateBlockMatrix(obj)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj

  TYPE(DOF_) :: dofobj
  INTEGER(I4B) :: IA(n + 1), JA(n * n), ii, jj, nnz

  nnz = 0
  IA(1) = 1
  DO ii = 1, n
    DO jj = 1, n
      nnz = nnz + 1
      JA(nnz) = jj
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

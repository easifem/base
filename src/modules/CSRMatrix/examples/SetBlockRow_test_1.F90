!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: SetBlockRow by row number (csrMat_setBlockRow1, 2)
!
! Description:
!   The matrix has two physical variables on 2 nodes, stored in
!   FMT_DOF: U with 2 space components and P with 1. The global rows
!   and columns are U1 = [1, 2], U2 = [3, 4] and P = [5, 6]. The
!   sparsity pattern is full (6 x 6). SetBlockRow changes the entries
!   of one row in the columns of the physical variable jvar, and keeps
!   all other entries.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: DOF_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetBlockRow
USE CSRMatrix_Method, ONLY: SetSparsity
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 6
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: mat
TYPE(DOF_) :: dof

CALL Initiate(obj=dof, tNodes=[2, 2], names=['U', 'P'], &
              spacecompo=[2, 1], timecompo=[1, 1], storagefmt=FMT_DOF)
CALL Initiate(obj=mat, ncol=n, nrow=n, idof=dof, jdof=dof)
CALL SetSparsity(obj=mat, row=1, col=[1, 2])
CALL SetSparsity(obj=mat, row=2, col=[1, 2])
CALL SetSparsity(obj=mat)

! Test 1: scalar value, columns of P (jvar = 2) in row 3
BLOCK
  REAL(DFP) :: expected(n, n)

  mat%A = 0.0_DFP
  CALL SetBlockRow(obj=mat, jvar=2, irow=3, VALUE=7.0_DFP)

  expected = 0.0_DFP
  expected(3, 5:6) = 7.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetBlockRow1: scalar, jvar = 2, irow = 3")
END BLOCK

! Test 2: scalar value, columns of U (jvar = 1) in row 6
BLOCK
  REAL(DFP) :: expected(n, n)

  mat%A = 1.0_DFP
  CALL SetBlockRow(obj=mat, jvar=1, irow=6, VALUE=-2.0_DFP)

  expected = 1.0_DFP
  expected(6, 1:4) = -2.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetBlockRow1: scalar, jvar = 1, irow = 6")
END BLOCK

! Test 3: row vector, columns of U (jvar = 1) in row 4
BLOCK
  REAL(DFP) :: expected(n, n), rowval(n)

  rowval = [10.0_DFP, 20.0_DFP, 30.0_DFP, 40.0_DFP, 50.0_DFP, 60.0_DFP]
  mat%A = 0.0_DFP
  CALL SetBlockRow(obj=mat, jvar=1, irow=4, VALUE=rowval)

  ! VALUE has one entry per column; only the U columns are used
  expected = 0.0_DFP
  expected(4, 1:4) = rowval(1:4)
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetBlockRow2: vector, jvar = 1, irow = 4")
END BLOCK

! Test 4: row vector, columns of P (jvar = 2) in row 2
BLOCK
  REAL(DFP) :: expected(n, n), rowval(n)

  rowval = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]
  mat%A = -1.0_DFP
  CALL SetBlockRow(obj=mat, jvar=2, irow=2, VALUE=rowval)

  expected = -1.0_DFP
  expected(2, 5:6) = rowval(5:6)
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetBlockRow2: vector, jvar = 2, irow = 2")
END BLOCK

CALL DEALLOCATE(mat)
CALL DEALLOCATE(dof)

CONTAINS

! Dense copy of a CSR matrix
FUNCTION ToDense(obj) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  REAL(DFP) :: ans(obj%csr%nrow, obj%csr%ncol)

  INTEGER(I4B) :: ii, kk

  ans = 0.0_DFP
  DO ii = 1, obj%csr%nrow
    DO kk = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
      ans(ii, obj%csr%JA(kk)) = obj%A(kk)
    END DO
  END DO
END FUNCTION ToDense

END PROGRAM main

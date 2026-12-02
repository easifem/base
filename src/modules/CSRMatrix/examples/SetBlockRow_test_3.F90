!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: SetBlockRow by node, space and time component
!   (csrMat_setBlockRow5, 6)
!
! Description:
!   The matrix has two physical variables on 2 nodes, stored in
!   FMT_DOF: U with 2 space components and P with 1. The global rows
!   and columns are U1 = [1, 2], U2 = [3, 4] and P = [5, 6]. The row
!   is given by the node number, the physical variable ivar and its
!   space and time components. SetBlockRow changes the entries of
!   this row in the columns of the physical variable jvar.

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

! Test 1: scalar value; node 1, U, space component 2 is row 3;
! columns of P
BLOCK
  REAL(DFP) :: expected(n, n)

  mat%A = 0.0_DFP
  CALL SetBlockRow(obj=mat, ivar=1, jvar=2, nodenum=1, spacecompo=2, &
                   timecompo=1, VALUE=3.0_DFP)

  expected = 0.0_DFP
  expected(3, 5:6) = 3.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetBlockRow5: scalar, node 1, ivar 1, spacecompo 2, jvar 2")
END BLOCK

! Test 2: row vector; node 2, U, space component 1 is row 2;
! columns of U
BLOCK
  REAL(DFP) :: expected(n, n), rowval(n)

  rowval = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]
  mat%A = 0.0_DFP
  CALL SetBlockRow(obj=mat, ivar=1, jvar=1, nodenum=2, spacecompo=1, &
                   timecompo=1, VALUE=rowval)

  ! VALUE has one entry per column; only the U columns are used
  expected = 0.0_DFP
  expected(2, 1:4) = rowval(1:4)
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetBlockRow6: vector, node 2, ivar 1, spacecompo 1, jvar 1")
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

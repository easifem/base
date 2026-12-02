!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Add a space matrix to one block of a space-time matrix
!
! Description:
!   The space matrix K is 2x2 with entries (1,1), (1,2) and (2,2).
!   The space-time matrix has two time components, so it is 4x4 and
!   has 2x2 blocks. Each block has the pattern of K, and row
!   2*(it-1)+i holds row i of K for time component it. The test adds
!   K to block (2,1) with scale 2, and to block (1,2) with the default
!   scale 1 (obj_AddToSTMatrix1).

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: AddToSTMatrix
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: kmat, stmat
REAL(DFP) :: expected(n, n)

! space matrix K = [1 2; 0 3]
CALL Initiate(obj=kmat, A=[1.0_DFP, 2.0_DFP, 3.0_DFP], IA=[1, 3, 4], &
              JA=[1, 2, 2])

! space-time matrix, two 2x2 blocks per block row
CALL Initiate(obj=stmat, A=SPREAD(0.0_DFP, 1, 12), &
              IA=[1, 5, 7, 11, 13], &
              JA=[1, 2, 3, 4, 2, 4, 1, 2, 3, 4, 2, 4])

! Test 1: K into block (2, 1) with scale 2
BLOCK
  stmat%A = 0.0_DFP
  CALL AddToSTMatrix(obj=stmat, VALUE=kmat, itimecompo=2, jtimecompo=1, &
                     scale=2.0_DFP)
  expected = 0.0_DFP
  expected(3, 1) = 2.0_DFP
  expected(3, 2) = 4.0_DFP
  expected(4, 2) = 6.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(stmat) - expected)) .LT. tol, &
          "obj_AddToSTMatrix1: block (2, 1), scale 2")
END BLOCK

! Test 2: K into block (1, 2), default scale, added twice
BLOCK
  stmat%A = 0.0_DFP
  CALL AddToSTMatrix(obj=stmat, VALUE=kmat, itimecompo=1, jtimecompo=2)
  CALL AddToSTMatrix(obj=stmat, VALUE=kmat, itimecompo=1, jtimecompo=2)
  expected = 0.0_DFP
  expected(1, 3) = 2.0_DFP
  expected(1, 4) = 4.0_DFP
  expected(2, 4) = 6.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(stmat) - expected)) .LT. tol, &
          "obj_AddToSTMatrix1: block (1, 2), added twice")
END BLOCK

CALL DEALLOCATE(kmat)
CALL DEALLOCATE(stmat)

CONTAINS

! Dense copy of a CSR matrix
FUNCTION ToDense(amat) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: amat
  REAL(DFP) :: ans(n, n)

  INTEGER(I4B) :: irow, kk

  ans = 0.0_DFP
  DO irow = 1, n
    DO kk = amat%csr%IA(irow), amat%csr%IA(irow + 1) - 1
      ans(irow, amat%csr%JA(kk)) = amat%A(kk)
    END DO
  END DO
END FUNCTION ToDense

END PROGRAM main

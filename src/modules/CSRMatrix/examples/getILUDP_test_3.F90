!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: getILUDP with column pivoting does not change obj
!
! Description:
!   The matrix is tridiag(-1, 0.1, -1) of size 10. With permtol = 0.5
!   getILUDP permutes the columns. Both forms, MSR arrays and
!   CSRMatrix_, must leave the column indices and the values of obj
!   unchanged. A second call on the same obj must give the same
!   permutation. Before the fix obj%csr%JA came back in the new
!   numbering (easifem/base#976).

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: getILUDP
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 10

! Test 1: MSR form (csrMat_getILUDP1)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP), ALLOCATABLE :: ALU(:), A0(:)
  INTEGER(I4B), ALLOCATABLE :: JLU(:), JU(:), IPERM(:), IPERM1(:)
  INTEGER(I4B), ALLOCATABLE :: JA0(:)
  INTEGER(I4B) :: ii

  CALL TriDiag(mat, 0.1_DFP)
  JA0 = mat%csr%JA
  A0 = mat%A
  CALL getILUDP(obj=mat, ALU=ALU, JLU=JLU, JU=JU, alpha=0.0_DFP, &
                droptol=0.0_DFP, permtol=0.5_DFP, mbloc=n, IPERM=IPERM)
  CALL OK(ANY(IPERM(1:n) .NE. [(ii, ii=1, n)]), &
          "MSR: columns are permuted")
  CALL OK(ALL(mat%csr%JA .EQ. JA0), "MSR: JA is not changed")
  CALL OK(ALL(mat%A .EQ. A0), "MSR: A is not changed")

  CALL getILUDP(obj=mat, ALU=ALU, JLU=JLU, JU=JU, alpha=0.0_DFP, &
                droptol=0.0_DFP, permtol=0.5_DFP, mbloc=n, IPERM=IPERM1)
  CALL OK(ALL(IPERM1 .EQ. IPERM), "MSR: second call, same IPERM")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: CSRMatrix_ form (csrMat_getILUDP2)
BLOCK
  TYPE(CSRMatrix_) :: mat, Pmat
  INTEGER(I4B), ALLOCATABLE :: IPERM(:), JA0(:)
  INTEGER(I4B) :: ii

  CALL TriDiag(mat, 0.1_DFP)
  JA0 = mat%csr%JA
  CALL getILUDP(obj=mat, Pmat=Pmat, alpha=0.0_DFP, droptol=0.0_DFP, &
                permtol=0.5_DFP, mbloc=n, IPERM=IPERM)
  CALL OK(ANY(IPERM(1:n) .NE. [(ii, ii=1, n)]), &
          "CSRMatrix_: columns are permuted")
  CALL OK(ALL(mat%csr%JA .EQ. JA0), "CSRMatrix_: JA is not changed")
  CALL DEALLOCATE(Pmat)
  CALL DEALLOCATE(mat)
END BLOCK

CONTAINS

! tridiag(-1, d, -1) of size n as CSRMatrix_
SUBROUTINE TriDiag(obj, d)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: d

  REAL(DFP) :: A(3 * n)
  INTEGER(I4B) :: IA(n + 1), JA(3 * n)
  INTEGER(I4B) :: ii, nnz

  nnz = 0
  IA(1) = 1
  DO ii = 1, n
    IF (ii .GT. 1) THEN
      nnz = nnz + 1
      A(nnz) = -1.0_DFP
      JA(nnz) = ii - 1
    END IF
    nnz = nnz + 1
    A(nnz) = d
    JA(nnz) = ii
    IF (ii .LT. n) THEN
      nnz = nnz + 1
      A(nnz) = -1.0_DFP
      JA(nnz) = ii + 1
    END IF
    IA(ii + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE TriDiag

END PROGRAM main

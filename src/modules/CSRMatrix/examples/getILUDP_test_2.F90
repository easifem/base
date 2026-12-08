!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: getILUDP on a small matrix, regression test of issue 689
!
! Description:
!   getILUDP used a first work size of 1.1 * nnz, and grew it by a
!   factor 1.2 with truncation. For the 2x2 dense matrix [[4, 1],
!   [1, 4]] (nnz = 4, MSR needs 5) the size never grew, and the
!   routine looped forever.
!   With alpha = 0, droptol = 0 and permtol = 0 nothing is dropped
!   and no column is swapped, so L U is equal to A.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: getILUDP
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 2
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: Ad(n, n) = RESHAPE( &
                        [4.0_DFP, 1.0_DFP, 1.0_DFP, 4.0_DFP], [n, n])

! Test 1: 2x2 dense matrix, MSR factors (csrMat_getILUDP1)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: L(n, n), U(n, n)
  REAL(DFP), ALLOCATABLE :: ALU(:)
  INTEGER(I4B), ALLOCATABLE :: JLU(:), JU(:), IPERM(:)
  INTEGER(I4B) :: ii

  CALL DenseToCSR(Ad, mat)
  CALL getILUDP(obj=mat, ALU=ALU, JLU=JLU, JU=JU, alpha=0.0_DFP, &
                droptol=0.0_DFP, permtol=0.0_DFP, mbloc=n, IPERM=IPERM)
  CALL MSRToLU(ALU, JLU, JU, L, U)
  CALL OK(MAXVAL(ABS(MATMUL(L, U) - Ad)) .LT. tol, &
          "getILUDP, 2x2 dense: L U = A")
  CALL OK(ALL(IPERM(1:n) .EQ. [(ii, ii=1, n)]), &
          "getILUDP, 2x2 dense: IPERM is the identity")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: 2x2 dense matrix, factors as CSRMatrix_ (csrMat_getILUDP2)
BLOCK
  TYPE(CSRMatrix_) :: mat, Pmat
  REAL(DFP) :: L(n, n), U(n, n)
  INTEGER(I4B), ALLOCATABLE :: IPERM(:)

  CALL DenseToCSR(Ad, mat)
  CALL getILUDP(obj=mat, Pmat=Pmat, alpha=0.0_DFP, droptol=0.0_DFP, &
                permtol=0.0_DFP, mbloc=n, IPERM=IPERM)
  CALL CSRToLU(Pmat, L, U)
  CALL OK(MAXVAL(ABS(MATMUL(L, U) - Ad)) .LT. tol, &
          "getILUDP, CSRMatrix_, 2x2 dense: L U = A")
  CALL DEALLOCATE(Pmat)
  CALL DEALLOCATE(mat)
END BLOCK

CONTAINS

! CSRMatrix_ with the nonzero entries of a dense matrix
SUBROUTINE DenseToCSR(dense, obj)
  REAL(DFP), INTENT(IN) :: dense(:, :)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj

  REAL(DFP) :: A(SIZE(dense))
  INTEGER(I4B) :: IA(SIZE(dense, 1) + 1), JA(SIZE(dense))
  INTEGER(I4B) :: ii, jj, nnz

  nnz = 0
  IA(1) = 1
  DO ii = 1, SIZE(dense, 1)
    DO jj = 1, SIZE(dense, 2)
      IF (dense(ii, jj) .NE. 0.0_DFP) THEN
        nnz = nnz + 1
        A(nnz) = dense(ii, jj)
        JA(nnz) = jj
      END IF
    END DO
    IA(ii + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE DenseToCSR

! Dense L (unit diagonal) and U from the MSR factors
SUBROUTINE MSRToLU(ALU, JLU, JU, L, U)
  REAL(DFP), INTENT(IN) :: ALU(:)
  INTEGER(I4B), INTENT(IN) :: JLU(:)
  INTEGER(I4B), INTENT(IN) :: JU(:)
  REAL(DFP), INTENT(OUT) :: L(:, :)
  REAL(DFP), INTENT(OUT) :: U(:, :)

  INTEGER(I4B) :: ii, kk

  L = 0.0_DFP
  U = 0.0_DFP
  DO ii = 1, SIZE(L, 1)
    L(ii, ii) = 1.0_DFP
    U(ii, ii) = 1.0_DFP / ALU(ii)
    DO kk = JLU(ii), JU(ii) - 1
      L(ii, JLU(kk)) = ALU(kk)
    END DO
    DO kk = JU(ii), JLU(ii + 1) - 1
      U(ii, JLU(kk)) = ALU(kk)
    END DO
  END DO
END SUBROUTINE MSRToLU

! Dense L (unit diagonal) and U from the factors in CSRMatrix_ format
SUBROUTINE CSRToLU(Pmat, L, U)
  TYPE(CSRMatrix_), INTENT(IN) :: Pmat
  REAL(DFP), INTENT(OUT) :: L(:, :)
  REAL(DFP), INTENT(OUT) :: U(:, :)

  INTEGER(I4B) :: ii, jj, kk

  L = 0.0_DFP
  U = 0.0_DFP
  DO ii = 1, SIZE(L, 1)
    L(ii, ii) = 1.0_DFP
    DO kk = Pmat%csr%IA(ii), Pmat%csr%IA(ii + 1) - 1
      jj = Pmat%csr%JA(kk)
      IF (jj .LT. ii) THEN
        L(ii, jj) = Pmat%A(kk)
      ELSE
        U(ii, jj) = Pmat%A(kk)
      END IF
    END DO
  END DO
END SUBROUTINE CSRToLU

END PROGRAM main

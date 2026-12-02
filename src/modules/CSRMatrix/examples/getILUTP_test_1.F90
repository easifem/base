!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: getILUTP, ILUT with column pivoting, MSR and CSRMatrix_
!
! Description:
!   The matrices are tridiag(-1, d, -1) of size 10.
!   With d = 2, permtol = 0 and droptol = 0, no column is permuted,
!   IPERM is the identity, and the product L U is equal to A.
!   With d = 0.1 and permtol = 0.5, the columns are permuted.
!   With lfil = n and droptol = 0 nothing is dropped, so L U is
!   equal to A with its columns permuted by IPERM(1:n).
!   getILUTP renumbers the column indices of obj%csr%JA; the loop
!   JA(k) = IPERM(JA(k)) gives back the original indices.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: getILUTP
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 10
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: MSR factors, no pivoting (csrMat_getILUTP1)
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: Ad(n, n), L(n, n), U(n, n)
  REAL(DFP), ALLOCATABLE :: ALU(:)
  INTEGER(I4B), ALLOCATABLE :: JLU(:), JU(:), IPERM(:)
  INTEGER(I4B), ALLOCATABLE :: JA0(:)
  INTEGER(I4B) :: ii

  CALL TriDiag(mat, Ad, 2.0_DFP)
  JA0 = mat%csr%JA
  CALL getILUTP(obj=mat, ALU=ALU, JLU=JLU, JU=JU, lfil=2_I4B, &
                droptol=0.0_DFP, permtol=0.0_DFP, mbloc=n, IPERM=IPERM)
  CALL MSRToLU(ALU, JLU, JU, L, U)
  CALL OK(MAXVAL(ABS(MATMUL(L, U) - Ad)) .LT. tol, &
          "getILUTP, MSR, permtol = 0: L U = A")
  CALL OK(ALL(IPERM(1:n) .EQ. [(ii, ii=1, n)]) .AND. &
          ALL(IPERM(n + 1:2 * n) .EQ. [(ii, ii=1, n)]), &
          "getILUTP, MSR, permtol = 0: IPERM is the identity")
  CALL OK(ALL(mat%csr%JA .EQ. JA0), &
          "getILUTP, MSR, permtol = 0: JA is not changed")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: MSR factors with column pivoting
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: Ad(n, n), Ap(n, n), L(n, n), U(n, n)
  REAL(DFP), ALLOCATABLE :: ALU(:)
  INTEGER(I4B), ALLOCATABLE :: JLU(:), JU(:), IPERM(:)
  INTEGER(I4B), ALLOCATABLE :: JA0(:)
  INTEGER(I4B) :: ii, kk

  CALL TriDiag(mat, Ad, 0.1_DFP)
  JA0 = mat%csr%JA
  CALL getILUTP(obj=mat, ALU=ALU, JLU=JLU, JU=JU, lfil=n, &
                droptol=0.0_DFP, permtol=0.5_DFP, mbloc=n, IPERM=IPERM)
  CALL OK(ANY(IPERM(1:n) .NE. [(ii, ii=1, n)]), &
          "getILUTP, MSR, permtol = 0.5: columns are permuted")
  DO ii = 1, n
    Ap(:, ii) = Ad(:, IPERM(ii))
  END DO
  CALL MSRToLU(ALU, JLU, JU, L, U)
  CALL OK(MAXVAL(ABS(MATMUL(L, U) - Ap)) .LT. tol, &
          "getILUTP, MSR, permtol = 0.5: L U = A P")
  DO kk = 1, SIZE(mat%csr%JA)
    mat%csr%JA(kk) = IPERM(mat%csr%JA(kk))
  END DO
  CALL OK(ALL(mat%csr%JA .EQ. JA0), &
          "getILUTP, MSR, permtol = 0.5: JA is restored with IPERM")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 3: factors in CSRMatrix_ format (csrMat_getILUTP2)
BLOCK
  TYPE(CSRMatrix_) :: mat, Pmat
  REAL(DFP) :: Ad(n, n), L(n, n), U(n, n)
  INTEGER(I4B), ALLOCATABLE :: IPERM(:)
  INTEGER(I4B) :: ii

  CALL TriDiag(mat, Ad, 2.0_DFP)
  CALL getILUTP(obj=mat, Pmat=Pmat, lfil=2_I4B, droptol=0.0_DFP, &
                permtol=0.0_DFP, mbloc=n, IPERM=IPERM)
  CALL CSRToLU(Pmat, L, U)
  CALL OK(MAXVAL(ABS(MATMUL(L, U) - Ad)) .LT. tol, &
          "getILUTP, CSRMatrix_: L U = A")
  CALL OK(ALL(IPERM(1:n) .EQ. [(ii, ii=1, n)]), &
          "getILUTP, CSRMatrix_: IPERM is the identity")
  CALL DEALLOCATE(Pmat)
  CALL DEALLOCATE(mat)
END BLOCK

CONTAINS

! tridiag(-1, d, -1) as CSRMatrix_ and as a dense matrix
SUBROUTINE TriDiag(obj, dense, d)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(OUT) :: dense(:, :)
  REAL(DFP), INTENT(IN) :: d

  REAL(DFP) :: A(3 * SIZE(dense, 1))
  INTEGER(I4B) :: IA(SIZE(dense, 1) + 1), JA(3 * SIZE(dense, 1))
  INTEGER(I4B) :: ii, jj, nnz

  dense = 0.0_DFP
  DO ii = 1, SIZE(dense, 1)
    dense(ii, ii) = d
    IF (ii .GT. 1) dense(ii, ii - 1) = -1.0_DFP
    IF (ii .LT. SIZE(dense, 1)) dense(ii, ii + 1) = -1.0_DFP
  END DO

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
END SUBROUTINE TriDiag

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

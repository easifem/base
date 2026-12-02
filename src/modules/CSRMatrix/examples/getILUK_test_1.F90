!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: getILUK, ILU with level of fill k, MSR and CSRMatrix_
!
! Description:
!   The matrix of size 10 has 4 on the diagonal and -1 at the
!   offsets -3, -1, +1 and +3. Its LU factors have fill-in.
!   ILU(0) (lfil = 0) keeps the pattern of A, and the product L U
!   is equal to A at every entry of this pattern.
!   ILU(1) (lfil = 1) keeps more entries, and the level of each kept
!   entry of U is at most 1.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: getILUK
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 10
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(CSRMatrix_) :: mat
REAL(DFP) :: Ad(n, n)
INTEGER(I4B) :: nnzA

CALL Banded(mat, Ad)
nnzA = COUNT(Ad .NE. 0.0_DFP)

! Test 1: MSR factors, ILU(0) (csrMat_getILUK1)
BLOCK
  REAL(DFP), ALLOCATABLE :: ALU(:)
  INTEGER(I4B), ALLOCATABLE :: JLU(:), JU(:), LEVS(:)
  REAL(DFP) :: L(n, n), U(n, n)
  INTEGER(I4B) :: ii

  CALL getILUK(obj=mat, ALU=ALU, JLU=JLU, JU=JU, lfil=0_I4B, &
               LEVS=LEVS)
  CALL OK(JLU(n + 1) - (n + 2) .EQ. nnzA - n, &
          "getILUK, MSR, lfil = 0: off-diagonal entries of A only")
  CALL MSRToLU(ALU, JLU, JU, L, U)
  CALL OK(MAXVAL(ABS(MATMUL(L, U) - Ad), MASK=Ad .NE. 0.0_DFP) &
          .LT. tol, "getILUK, MSR, lfil = 0: L U = A on pattern of A")
  CALL OK(ALL([(ALL(LEVS(JU(ii):JLU(ii + 1) - 1) .EQ. 0), &
                ii=1, n)]), &
          "getILUK, MSR, lfil = 0: levels of U are 0")
END BLOCK

! Test 2: MSR factors, ILU(1)
BLOCK
  REAL(DFP), ALLOCATABLE :: ALU(:)
  INTEGER(I4B), ALLOCATABLE :: JLU(:), JU(:), LEVS(:)
  INTEGER(I4B) :: ii

  CALL getILUK(obj=mat, ALU=ALU, JLU=JLU, JU=JU, lfil=1_I4B, &
               LEVS=LEVS)
  CALL OK(JLU(n + 1) - (n + 2) .GT. nnzA - n, &
          "getILUK, MSR, lfil = 1: fill-in entries are kept")
  CALL OK(ALL([(ALL(LEVS(JU(ii):JLU(ii + 1) - 1) .LE. 1), &
                ii=1, n)]), &
          "getILUK, MSR, lfil = 1: levels of U are at most 1")
END BLOCK

! Test 3: factors in CSRMatrix_ format (csrMat_getILUK2)
BLOCK
  TYPE(CSRMatrix_) :: Pmat
  INTEGER(I4B), ALLOCATABLE :: LEVS(:)
  REAL(DFP) :: L(n, n), U(n, n)

  CALL getILUK(obj=mat, Pmat=Pmat, lfil=0_I4B, LEVS=LEVS)
  CALL CSRToLU(Pmat, L, U)
  CALL OK(MAXVAL(ABS(MATMUL(L, U) - Ad), MASK=Ad .NE. 0.0_DFP) &
          .LT. tol, "getILUK, CSRMatrix_: L U = A on pattern of A")
  CALL OK(Pmat%csr%IA(n + 1) - 1 .EQ. nnzA, &
          "getILUK, CSRMatrix_: same number of entries as A")
  CALL DEALLOCATE(Pmat)
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Banded matrix: 4 on the diagonal, -1 at offsets -3, -1, +1, +3
SUBROUTINE Banded(obj, dense)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(OUT) :: dense(:, :)

  REAL(DFP) :: A(SIZE(dense))
  INTEGER(I4B) :: IA(SIZE(dense, 1) + 1), JA(SIZE(dense))
  INTEGER(I4B) :: ii, jj, nnz

  dense = 0.0_DFP
  DO ii = 1, SIZE(dense, 1)
    DO jj = 1, SIZE(dense, 2)
      SELECT CASE (ABS(ii - jj))
      CASE (0)
        dense(ii, jj) = 4.0_DFP
      CASE (1, 3)
        dense(ii, jj) = -1.0_DFP
      CASE DEFAULT
        dense(ii, jj) = 0.0_DFP
      END SELECT
    END DO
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
END SUBROUTINE Banded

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

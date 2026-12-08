!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: getILUK on small matrices, regression test of issue 689
!
! Description:
!   getILUK used a first work size of 1.1 * nnz, and grew it by a
!   factor 1.2 with truncation. For the 2x2 dense matrix [[4, 1],
!   [1, 4]] (nnz = 4, MSR needs 5) the size never grew, and the
!   routine looped forever. For a 5x5 diagonal matrix it wrote
!   JLU(6) into an array of size 5.
!   With lfil = 0 the LU factors of a 2x2 dense matrix and of a
!   diagonal matrix have no fill-in, so L U is equal to A.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: getILUK
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: 2x2 dense matrix, MSR factors (csrMat_getILUK1)
BLOCK
  INTEGER(I4B), PARAMETER :: n = 2
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: Ad(n, n), L(n, n), U(n, n)
  REAL(DFP), ALLOCATABLE :: ALU(:)
  INTEGER(I4B), ALLOCATABLE :: JLU(:), JU(:), LEVS(:)

  Ad = RESHAPE([4.0_DFP, 1.0_DFP, 1.0_DFP, 4.0_DFP], [n, n])
  CALL DenseToCSR(Ad, mat)
  CALL getILUK(obj=mat, ALU=ALU, JLU=JLU, JU=JU, lfil=0_I4B, &
               LEVS=LEVS)
  CALL MSRToLU(ALU, JLU, JU, L, U)
  CALL OK(MAXVAL(ABS(MATMUL(L, U) - Ad)) .LT. tol, &
          "getILUK, 2x2 dense: L U = A")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: 5x5 diagonal matrix, MSR factors
BLOCK
  INTEGER(I4B), PARAMETER :: n = 5
  REAL(DFP), PARAMETER :: d(n) = [2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, &
                                  6.0_DFP]
  TYPE(CSRMatrix_) :: mat
  REAL(DFP), ALLOCATABLE :: ALU(:)
  INTEGER(I4B), ALLOCATABLE :: JLU(:), JU(:), LEVS(:)

  CALL Initiate(obj=mat, A=d, IA=[1, 2, 3, 4, 5, 6], JA=[1, 2, 3, 4, 5])
  CALL getILUK(obj=mat, ALU=ALU, JLU=JLU, JU=JU, lfil=0_I4B, &
               LEVS=LEVS)
  CALL OK(SIZE(JLU) .GE. n + 1, &
          "getILUK, 5x5 diagonal: JLU has room for JLU(n + 1)")
  CALL OK(JLU(n + 1) .EQ. n + 2, &
          "getILUK, 5x5 diagonal: no off-diagonal entries")
  CALL OK(ALL(ABS(ALU(1:n) * d - 1.0_DFP) .LT. tol), &
          "getILUK, 5x5 diagonal: ALU(1:n) is the inverse diagonal")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 3: 2x2 dense matrix, factors as CSRMatrix_ (csrMat_getILUK2)
BLOCK
  INTEGER(I4B), PARAMETER :: n = 2
  TYPE(CSRMatrix_) :: mat, Pmat
  REAL(DFP) :: Ad(n, n), L(n, n), U(n, n)
  INTEGER(I4B), ALLOCATABLE :: LEVS(:)

  Ad = RESHAPE([4.0_DFP, 1.0_DFP, 1.0_DFP, 4.0_DFP], [n, n])
  CALL DenseToCSR(Ad, mat)
  CALL getILUK(obj=mat, Pmat=Pmat, lfil=0_I4B, LEVS=LEVS)
  CALL CSRToLU(Pmat, L, U)
  CALL OK(MAXVAL(ABS(MATMUL(L, U) - Ad)) .LT. tol, &
          "getILUK, CSRMatrix_, 2x2 dense: L U = A")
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

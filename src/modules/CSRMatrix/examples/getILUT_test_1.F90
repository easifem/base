!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: getILUT, ILUT factors in MSR and in CSRMatrix_ format
!
! Description:
!   The matrix is the 1D Laplacian tridiag(-1, 2, -1) of size 10.
!   Its LU factors have no fill-in. With lfil = 2 and droptol = 0,
!   ILUT keeps every entry, so the product L U is equal to A.
!   (SPARSKIT keeps at most lfil - 1 off-diagonal entries per row
!   of U, so lfil = 1 would drop the upper diagonal.)
!   With lfil = 0, ILUT keeps only the diagonal of U, which is
!   the diagonal of A.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: getILUT
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 10
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(CSRMatrix_) :: mat
REAL(DFP) :: Ad(n, n)

CALL Laplace1D(mat, Ad)

! Test 1: MSR factors, lfil = 2, droptol = 0 (csrMat_getILUT1)
BLOCK
  REAL(DFP), ALLOCATABLE :: ALU(:)
  INTEGER(I4B), ALLOCATABLE :: JLU(:), JU(:)
  REAL(DFP) :: L(n, n), U(n, n)

  CALL getILUT(obj=mat, ALU=ALU, JLU=JLU, JU=JU, lfil=2_I4B, &
               droptol=0.0_DFP)
  CALL MSRToLU(ALU, JLU, JU, L, U)
  CALL OK(MAXVAL(ABS(MATMUL(L, U) - Ad)) .LT. tol, &
          "getILUT, MSR, lfil = 2: L U = A")
  CALL OK(JLU(n + 1) - (n + 2) .EQ. 2 * (n - 1), &
          "getILUT, MSR, lfil = 2: number of off-diagonal entries")
END BLOCK

! Test 2: MSR factors, lfil = 0 keeps only the diagonal
BLOCK
  REAL(DFP), ALLOCATABLE :: ALU(:)
  INTEGER(I4B), ALLOCATABLE :: JLU(:), JU(:)

  CALL getILUT(obj=mat, ALU=ALU, JLU=JLU, JU=JU, lfil=0_I4B, &
               droptol=0.0_DFP)
  CALL OK(JLU(n + 1) .EQ. n + 2, &
          "getILUT, MSR, lfil = 0: no off-diagonal entries")
  CALL OK(MAXVAL(ABS(ALU(1:n) - 0.5_DFP)) .LT. tol, &
          "getILUT, MSR, lfil = 0: inverse diagonal is 1/2")
END BLOCK

! Test 3: factors in CSRMatrix_ format (csrMat_getILUT2)
BLOCK
  TYPE(CSRMatrix_) :: Pmat
  REAL(DFP) :: L(n, n), U(n, n)

  CALL getILUT(obj=mat, Pmat=Pmat, lfil=2_I4B, droptol=0.0_DFP)
  CALL CSRToLU(Pmat, L, U)
  CALL OK(MAXVAL(ABS(MATMUL(L, U) - Ad)) .LT. tol, &
          "getILUT, CSRMatrix_: L U = A")
  CALL OK(Pmat%csr%IA(n + 1) - 1 .EQ. 3 * n - 2, &
          "getILUT, CSRMatrix_: number of entries")
  CALL DEALLOCATE(Pmat)
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! 1D Laplacian tridiag(-1, 2, -1) as CSRMatrix_ and as a dense matrix
SUBROUTINE Laplace1D(obj, dense)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(OUT) :: dense(:, :)

  REAL(DFP) :: A(3 * SIZE(dense, 1))
  INTEGER(I4B) :: IA(SIZE(dense, 1) + 1), JA(3 * SIZE(dense, 1))
  INTEGER(I4B) :: ii, jj, nnz

  dense = 0.0_DFP
  DO ii = 1, SIZE(dense, 1)
    dense(ii, ii) = 2.0_DFP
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
END SUBROUTINE Laplace1D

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

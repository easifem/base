!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: getILUD, ILU with threshold dropping and diagonal compensation
!
! Description:
!   The matrix is the 1D Laplacian tridiag(-1, 2, -1) of size 10.
!   Its LU factors have no fill-in. With alpha = 0 and droptol = 0,
!   nothing is dropped, so the product L U is equal to A.
!   With droptol = 10 every off-diagonal entry is dropped. With
!   alpha = 0.5, half of the sum of the dropped entries of a row is
!   added to its diagonal: 1.5 in the first and last rows, 1.0 in
!   the other rows.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: getILUD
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

! Test 1: MSR factors, alpha = 0, droptol = 0 (csrMat_getILUD1)
BLOCK
  REAL(DFP), ALLOCATABLE :: ALU(:)
  INTEGER(I4B), ALLOCATABLE :: JLU(:), JU(:)
  REAL(DFP) :: L(n, n), U(n, n)

  CALL getILUD(obj=mat, ALU=ALU, JLU=JLU, JU=JU, alpha=0.0_DFP, &
               droptol=0.0_DFP)
  CALL MSRToLU(ALU, JLU, JU, L, U)
  CALL OK(MAXVAL(ABS(MATMUL(L, U) - Ad)) .LT. tol, &
          "getILUD, MSR, droptol = 0: L U = A")
END BLOCK

! Test 2: MSR factors, all off-diagonal entries dropped, alpha = 0.5
BLOCK
  REAL(DFP), ALLOCATABLE :: ALU(:)
  INTEGER(I4B), ALLOCATABLE :: JLU(:), JU(:)
  REAL(DFP) :: diag(n)

  CALL getILUD(obj=mat, ALU=ALU, JLU=JLU, JU=JU, alpha=0.5_DFP, &
               droptol=10.0_DFP)
  CALL OK(JLU(n + 1) .EQ. n + 2, &
          "getILUD, MSR, droptol = 10: no off-diagonal entries")
  diag = 1.0_DFP
  diag(1) = 1.5_DFP
  diag(n) = 1.5_DFP
  CALL OK(MAXVAL(ABS(ALU(1:n) - 1.0_DFP / diag)) .LT. tol, &
          "getILUD, MSR, alpha = 0.5: compensated diagonal")
END BLOCK

! Test 3: factors in CSRMatrix_ format (csrMat_getILUD2)
BLOCK
  TYPE(CSRMatrix_) :: Pmat
  REAL(DFP) :: L(n, n), U(n, n)

  CALL getILUD(obj=mat, Pmat=Pmat, alpha=0.0_DFP, droptol=0.0_DFP)
  CALL CSRToLU(Pmat, L, U)
  CALL OK(MAXVAL(ABS(MATMUL(L, U) - Ad)) .LT. tol, &
          "getILUD, CSRMatrix_: L U = A")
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

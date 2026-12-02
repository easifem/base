!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: LUTSolve solves (L U)^T x = b with the factors from getILUT
!
! Description:
!   A small non-symmetric matrix A is factored with getILUT. With
!   lfil = n and droptol = 0 nothing is dropped, so L U = A and
!   LUTSolve returns the solution of A^T x = b. The result is the same
!   as LUSolve with isTranspose = .TRUE.. With lfil = 1 the factors
!   are incomplete: the test builds L and U from ALU and JLU and checks
!   (L U)^T x = b. For the identity matrix, x = b.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: getILUT
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: LUSolve
USE CSRMatrix_Method, ONLY: LUTSolve
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 5
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: Ad(n, n) = RESHAPE(REAL([ &
                        5, -1, 0, 2, 0, &
                        -2, 6, -1, 0, 1, &
                        0, -1, 5, -2, 0, &
                        1, 0, -1, 6, -2, &
                        0, 2, 0, -1, 5], DFP), [n, n], ORDER=[2, 1])
!! non-symmetric, diagonally dominant matrix, given row by row

TYPE(CSRMatrix_) :: mat
REAL(DFP), ALLOCATABLE :: alu(:)
INTEGER(I4B), ALLOCATABLE :: jlu(:), ju(:)
REAL(DFP) :: x(n), b(n)

CALL InitiateCSR(mat, Ad)

! lfil = n and droptol = 0: complete factors, L U = A
CALL getILUT(obj=mat, ALU=alu, JLU=jlu, JU=ju, lfil=n, droptol=0.0_DFP)

b = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]

! Test 1: complete factors: A^T x = b
BLOCK
  x = 0.0_DFP
  CALL LUTSolve(sol=x, rhs=b, alu=alu, jlu=jlu, ju=ju)
  CALL OK(MAXVAL(ABS(MATMUL(TRANSPOSE(Ad), x) - b)) .LT. tol, &
          "LUTSolve: A^T x = b")
END BLOCK

! Test 2: same result as LUSolve with isTranspose = .TRUE.
BLOCK
  REAL(DFP) :: x2(n)

  x = 0.0_DFP
  CALL LUTSolve(sol=x, rhs=b, alu=alu, jlu=jlu, ju=ju)
  x2 = 0.0_DFP
  CALL LUSolve(sol=x2, rhs=b, alu=alu, jlu=jlu, ju=ju, &
               isTranspose=.TRUE._LGT)
  CALL OK(MAXVAL(ABS(x - x2)) .LT. tol, &
          "LUTSolve: same as LUSolve with isTranspose = T")
END BLOCK

! Test 3: incomplete factors (lfil = 1): (L U)^T x = b
BLOCK
  REAL(DFP), ALLOCATABLE :: alu1(:)
  INTEGER(I4B), ALLOCATABLE :: jlu1(:), ju1(:)
  REAL(DFP) :: L(n, n), U(n, n)

  CALL getILUT(obj=mat, ALU=alu1, JLU=jlu1, JU=ju1, lfil=1, &
               droptol=0.0_DFP)
  CALL MSRToLU(alu1, jlu1, L, U)

  x = 0.0_DFP
  CALL LUTSolve(sol=x, rhs=b, alu=alu1, jlu=jlu1, ju=ju1)
  CALL OK(MAXVAL(ABS(MATMUL(TRANSPOSE(MATMUL(L, U)), x) - b)) &
          .LT. tol, "LUTSolve: lfil = 1: (L U)^T x = b")
END BLOCK

! Test 4: identity matrix: x = b
BLOCK
  TYPE(CSRMatrix_) :: eye
  REAL(DFP), ALLOCATABLE :: alu1(:)
  INTEGER(I4B), ALLOCATABLE :: jlu1(:), ju1(:)
  REAL(DFP) :: Id(n, n)
  INTEGER(I4B) :: ii

  Id = 0.0_DFP
  DO ii = 1, n
    Id(ii, ii) = 1.0_DFP
  END DO
  CALL InitiateCSR(eye, Id)
  CALL getILUT(obj=eye, ALU=alu1, JLU=jlu1, JU=ju1, lfil=1, &
               droptol=0.0_DFP)
  x = 0.0_DFP
  CALL LUTSolve(sol=x, rhs=b, alu=alu1, jlu=jlu1, ju=ju1)
  CALL OK(MAXVAL(ABS(x - b)) .LT. tol, "LUTSolve: identity: x = b")
  CALL DEALLOCATE(eye)
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! CSR matrix with the nonzero entries of a dense matrix
SUBROUTINE InitiateCSR(csrMat, dense)
  TYPE(CSRMatrix_), INTENT(INOUT) :: csrMat
  REAL(DFP), INTENT(IN) :: dense(:, :)

  REAL(DFP) :: A(SIZE(dense))
  INTEGER(I4B) :: IA(SIZE(dense, 1) + 1), JA(SIZE(dense)), ii, jj, nnz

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
  CALL Initiate(obj=csrMat, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE InitiateCSR

! Dense L (unit diagonal) and U from the MSR factors of getILUT.
! Row i: aa(i) = 1 / U(i, i). Entries ja(i) : ja(i + 1) - 1 hold
! the off-diagonal entries; a column below i is in L, above i in U.
SUBROUTINE MSRToLU(aa, ja, L, U)
  REAL(DFP), INTENT(IN) :: aa(:)
  INTEGER(I4B), INTENT(IN) :: ja(:)
  REAL(DFP), INTENT(OUT) :: L(:, :)
  REAL(DFP), INTENT(OUT) :: U(:, :)

  INTEGER(I4B) :: ii, kk

  L = 0.0_DFP
  U = 0.0_DFP
  DO ii = 1, SIZE(L, 1)
    L(ii, ii) = 1.0_DFP
    U(ii, ii) = 1.0_DFP / aa(ii)
    DO kk = ja(ii), ja(ii + 1) - 1
      IF (ja(kk) .LT. ii) THEN
        L(ii, ja(kk)) = aa(kk)
      ELSE
        U(ii, ja(kk)) = aa(kk)
      END IF
    END DO
  END DO
END SUBROUTINE MSRToLU

END PROGRAM main

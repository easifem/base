!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: LUSolve solves (L U) x = b with the factors from getILUT
!
! Description:
!   A small non-symmetric matrix A is factored with getILUT. With
!   lfil = n and droptol = 0 nothing is dropped, so L U = A and
!   LUSolve returns the solution of A x = b. With isTranspose = .TRUE.
!   it returns the solution of A^T x = b. With lfil = 1 the factors
!   are incomplete: the test builds L and U from ALU, JLU and JU and
!   checks (L U) x = b. A 1 x 1 matrix is checked as well.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: getILUT
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: LUSolve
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

! Test 1: complete factors, isTranspose absent: A x = b
BLOCK
  x = 0.0_DFP
  CALL LUSolve(sol=x, rhs=b, alu=alu, jlu=jlu, ju=ju)
  CALL OK(MAXVAL(ABS(MATMUL(Ad, x) - b)) .LT. tol, &
          "LUSolve: A x = b")
END BLOCK

! Test 2: complete factors, isTranspose = .FALSE.: A x = b
BLOCK
  x = 0.0_DFP
  CALL LUSolve(sol=x, rhs=b, alu=alu, jlu=jlu, ju=ju, &
               isTranspose=.FALSE._LGT)
  CALL OK(MAXVAL(ABS(MATMUL(Ad, x) - b)) .LT. tol, &
          "LUSolve: isTranspose = F: A x = b")
END BLOCK

! Test 3: complete factors, isTranspose = .TRUE.: A^T x = b
BLOCK
  x = 0.0_DFP
  CALL LUSolve(sol=x, rhs=b, alu=alu, jlu=jlu, ju=ju, &
               isTranspose=.TRUE._LGT)
  CALL OK(MAXVAL(ABS(MATMUL(TRANSPOSE(Ad), x) - b)) .LT. tol, &
          "LUSolve: isTranspose = T: A^T x = b")
END BLOCK

! Test 4: incomplete factors (lfil = 1): (L U) x = b
BLOCK
  REAL(DFP), ALLOCATABLE :: alu1(:)
  INTEGER(I4B), ALLOCATABLE :: jlu1(:), ju1(:)
  REAL(DFP) :: L(n, n), U(n, n)

  CALL getILUT(obj=mat, ALU=alu1, JLU=jlu1, JU=ju1, lfil=1, &
               droptol=0.0_DFP)
  CALL MSRToLU(alu1, jlu1, L, U)
  CALL OK(MAXVAL(ABS(MATMUL(L, U) - Ad)) .GT. tol, &
          "LUSolve: lfil = 1: L U is not A")

  x = 0.0_DFP
  CALL LUSolve(sol=x, rhs=b, alu=alu1, jlu=jlu1, ju=ju1)
  CALL OK(MAXVAL(ABS(MATMUL(L, MATMUL(U, x)) - b)) .LT. tol, &
          "LUSolve: lfil = 1: (L U) x = b")
END BLOCK

! Test 5: 1 x 1 matrix: x = b / a
BLOCK
  TYPE(CSRMatrix_) :: mat1
  REAL(DFP), ALLOCATABLE :: alu1(:)
  INTEGER(I4B), ALLOCATABLE :: jlu1(:), ju1(:)
  REAL(DFP) :: x1(1)

  CALL InitiateCSR(mat1, RESHAPE([4.0_DFP], [1, 1]))
  CALL getILUT(obj=mat1, ALU=alu1, JLU=jlu1, JU=ju1, lfil=1, &
               droptol=0.0_DFP)
  x1 = 0.0_DFP
  CALL LUSolve(sol=x1, rhs=[2.0_DFP], alu=alu1, jlu=jlu1, ju=ju1)
  CALL OK(ABS(x1(1) - 0.5_DFP) .LT. tol, "LUSolve: 1 x 1 matrix")
  CALL DEALLOCATE(mat1)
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

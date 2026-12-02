!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: SchurMatVec, y = S x and y = transpose(S) x
!
! Description:
!   S = transpose(B) inv(A) B is the Schur complement of A. A is a
!   3 x 3 matrix with a known inverse and B is a 3 x 2 matrix, so S is
!   2 x 2. SchurMatVec uses the stored SuperLU factors of A, so A is
!   factored first with one call to LinSolve.
!
!   - Test 1: non-symmetric A, y = S x (isTranspose absent).
!   - Test 2: non-symmetric A, y = transpose(S) x (isTranspose true).
!   - Test 3: symmetric A, y = transpose(S) x with isASym true; S is
!     symmetric, so y = S x.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: LinSolve
USE CSRMatrix_Method, ONLY: SchurMatVec
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3, m = 2
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: Ad(n, n) = RESHAPE(REAL([ &
                        1, 0, 0, &
                        1, 1, 0, &
                        0, 1, 1], DFP), [n, n])
!! non-symmetric A, given column by column: rows [1 1 0], [0 1 1], [0 0 1]
REAL(DFP), PARAMETER :: AdInv(n, n) = RESHAPE(REAL([ &
                        1, 0, 0, &
                        -1, 1, 0, &
                        1, -1, 1], DFP), [n, n])
!! inverse of Ad, given column by column
REAL(DFP), PARAMETER :: Sd(n, n) = RESHAPE(REAL([ &
                        2, 0, 0, &
                        0, 4, 0, &
                        0, 0, 5], DFP), [n, n])
!! symmetric A, diagonal
REAL(DFP), PARAMETER :: Bd(n, m) = RESHAPE(REAL([ &
                        1, 2, 0, &
                        0, 1, 3], DFP), [n, m])
!! B, given column by column
REAL(DFP), PARAMETER :: x(m) = [1.0_DFP, 2.0_DFP]

TYPE(CSRMatrix_) :: matA, matB

CALL InitiateCSR(matB, Bd)

! Test 1: non-symmetric A, y = S x
BLOCK
  REAL(DFP) :: y(m), expected(m)

  CALL InitiateCSR(matA, Ad)
  CALL Factor(matA)

  ! S = [3 -2; 2 7], so S x = [-1, 16]
  expected = MATMUL(TRANSPOSE(Bd), MATMUL(AdInv, MATMUL(Bd, x)))
  y = 0.0_DFP
  CALL SchurMatVec(A=matA, B=matB, x=x, y=y)
  CALL OK(MAXVAL(ABS(y - expected)) .LT. tol, "SchurMatVec: y = S x")
  CALL OK(MAXVAL(ABS(y - [-1.0_DFP, 16.0_DFP])) .LT. tol, &
          "SchurMatVec: y = S x, exact values")
END BLOCK

! Test 2: non-symmetric A, y = transpose(S) x
BLOCK
  REAL(DFP) :: y(m), expected(m)

  ! transpose(S) = transpose(B) transpose(inv(A)) B
  expected = MATMUL(TRANSPOSE(Bd), &
                    MATMUL(TRANSPOSE(AdInv), MATMUL(Bd, x)))
  y = 0.0_DFP
  CALL SchurMatVec(A=matA, B=matB, x=x, y=y, isTranspose=.TRUE._LGT, &
                   isASym=.FALSE._LGT)
  CALL OK(MAXVAL(ABS(y - expected)) .LT. tol, &
          "SchurMatVec: y = transpose(S) x")
  CALL OK(MAXVAL(ABS(y - [7.0_DFP, 12.0_DFP])) .LT. tol, &
          "SchurMatVec: y = transpose(S) x, exact values")
  CALL DEALLOCATE(matA)
END BLOCK

! Test 3: symmetric A, isASym true
BLOCK
  REAL(DFP) :: y(m), yt(m), expected(m), SdInv(n, n)
  INTEGER(I4B) :: ii

  CALL InitiateCSR(matA, Sd)
  CALL Factor(matA)

  SdInv = 0.0_DFP
  DO ii = 1, n
    SdInv(ii, ii) = 1.0_DFP / Sd(ii, ii)
  END DO
  expected = MATMUL(TRANSPOSE(Bd), MATMUL(SdInv, MATMUL(Bd, x)))

  y = 0.0_DFP
  CALL SchurMatVec(A=matA, B=matB, x=x, y=y, isTranspose=.FALSE._LGT)
  yt = 0.0_DFP
  CALL SchurMatVec(A=matA, B=matB, x=x, y=yt, isTranspose=.TRUE._LGT, &
                   isASym=.TRUE._LGT)
  CALL OK(MAXVAL(ABS(y - expected)) .LT. tol, &
          "SchurMatVec: symmetric A, y = S x")
  CALL OK(MAXVAL(ABS(yt - expected)) .LT. tol, &
          "SchurMatVec: symmetric A, isASym, y = transpose(S) x")
  CALL DEALLOCATE(matA)
END BLOCK

CALL DEALLOCATE(matB)

CONTAINS

! Factor A with SuperLU, so that SchurMatVec can use the factors
SUBROUTINE Factor(mat)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat

  REAL(DFP) :: b(SIZE(mat%csr%IA) - 1)
  INTEGER(I4B) :: info

  b = 1.0_DFP
  CALL LinSolve(A=mat, B=b, isFactored=.FALSE._LGT, info=info)
  CALL OK(info .EQ. 0, "LinSolve: A is factored")
END SUBROUTINE Factor

! CSR matrix with the nonzero entries of a dense matrix
SUBROUTINE InitiateCSR(mat, dense)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat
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
  CALL Initiate(obj=mat, A=A(1:nnz), IA=IA, JA=JA(1:nnz), &
                ncol=SIZE(dense, 2))
END SUBROUTINE InitiateCSR

END PROGRAM main

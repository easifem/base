!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Permute moves the rows and the columns of a CSRMatrix
!
! Description:
!   rowPERM(i) is the new position of row i and colPERM(j) the new
!   position of column j, so B(rowPERM(i), colPERM(j)) = A(i, j).
!   The test covers both permutations, a symmetric permutation
!   (symPERM = .TRUE., rowPERM used for rows and columns), a row
!   permutation only, and a column permutation only.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Permute
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: Ad(n, n) = RESHAPE([ &
                        1.0_DFP, 2.0_DFP, 0.0_DFP, 0.0_DFP, &
                        3.0_DFP, 4.0_DFP, 5.0_DFP, 0.0_DFP, &
                        0.0_DFP, 6.0_DFP, 7.0_DFP, 8.0_DFP, &
                        9.0_DFP, 0.0_DFP, 0.0_DFP, 10.0_DFP], &
                        [n, n], ORDER=[2, 1])
!! matrix given row by row
INTEGER(I4B), PARAMETER :: p(n) = [2, 3, 4, 1]
INTEGER(I4B), PARAMETER :: q(n) = [4, 3, 2, 1]
INTEGER(I4B), PARAMETER :: id(n) = [1, 2, 3, 4]
TYPE(CSRMatrix_) :: mat

CALL InitiateCSR(mat, Ad)

! Test 1: rows and columns, B(p(i), q(j)) = A(i, j)
BLOCK
  TYPE(CSRMatrix_) :: matOut
  REAL(DFP), ALLOCATABLE :: Bd(:, :)

  matOut = Permute(obj=mat, rowPERM=p, colPERM=q)
  Bd = matOut
  CALL OK(MAXVAL(ABS(Bd - Permuted(Ad, p, q))) .LT. tol, &
          "Permute: rowPERM and colPERM")
  CALL DEALLOCATE(matOut)
END BLOCK

! Test 2: symmetric permutation, B(p(i), p(j)) = A(i, j)
BLOCK
  TYPE(CSRMatrix_) :: matOut
  REAL(DFP), ALLOCATABLE :: Bd(:, :)

  matOut = Permute(obj=mat, rowPERM=p, symPERM=.TRUE._LGT)
  Bd = matOut
  CALL OK(MAXVAL(ABS(Bd - Permuted(Ad, p, p))) .LT. tol, &
          "Permute: symPERM with rowPERM")
  CALL DEALLOCATE(matOut)
END BLOCK

! Test 3: symmetric permutation given by colPERM
BLOCK
  TYPE(CSRMatrix_) :: matOut
  REAL(DFP), ALLOCATABLE :: Bd(:, :)

  matOut = Permute(obj=mat, colPERM=q, symPERM=.TRUE._LGT)
  Bd = matOut
  CALL OK(MAXVAL(ABS(Bd - Permuted(Ad, q, q))) .LT. tol, &
          "Permute: symPERM with colPERM")
  CALL DEALLOCATE(matOut)
END BLOCK

! Test 4: rows only, B(p(i), j) = A(i, j)
BLOCK
  TYPE(CSRMatrix_) :: matOut
  REAL(DFP), ALLOCATABLE :: Bd(:, :)

  matOut = Permute(obj=mat, rowPERM=p)
  Bd = matOut
  CALL OK(MAXVAL(ABS(Bd - Permuted(Ad, p, id))) .LT. tol, &
          "Permute: rowPERM only")
  CALL DEALLOCATE(matOut)
END BLOCK

! Test 5: columns only, B(i, q(j)) = A(i, j)
BLOCK
  TYPE(CSRMatrix_) :: matOut
  REAL(DFP), ALLOCATABLE :: Bd(:, :)

  matOut = Permute(obj=mat, colPERM=q)
  Bd = matOut
  CALL OK(MAXVAL(ABS(Bd - Permuted(Ad, id, q))) .LT. tol, &
          "Permute: colPERM only")
  CALL DEALLOCATE(matOut)
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Dense matrix B with B(rp(i), cp(j)) = dense(i, j)
FUNCTION Permuted(dense, rp, cp) RESULT(ans)
  REAL(DFP), INTENT(IN) :: dense(:, :)
  INTEGER(I4B), INTENT(IN) :: rp(:)
  INTEGER(I4B), INTENT(IN) :: cp(:)
  REAL(DFP) :: ans(SIZE(dense, 1), SIZE(dense, 2))

  INTEGER(I4B) :: ii, jj

  DO jj = 1, SIZE(dense, 2)
    DO ii = 1, SIZE(dense, 1)
      ans(rp(ii), cp(jj)) = dense(ii, jj)
    END DO
  END DO
END FUNCTION Permuted

! CSR matrix with the nonzero entries of a dense matrix
SUBROUTINE InitiateCSR(obj, dense)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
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
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE InitiateCSR

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: PermuteColumn moves the columns of a CSRMatrix
!
! Description:
!   PERM(j) is the new position of column j: column j of the input
!   becomes column PERM(j) of the result, B(:, PERM(j)) = A(:, j).
!   A 4 by 4 matrix is permuted with PERM = [2, 3, 4, 1].

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: PermuteColumn
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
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
INTEGER(I4B), PARAMETER :: perm(n) = [2, 3, 4, 1]
TYPE(CSRMatrix_) :: mat

CALL InitiateCSR(mat, Ad)

! Test 1: B(:, perm(j)) = A(:, j)
BLOCK
  TYPE(CSRMatrix_) :: matOut
  REAL(DFP), ALLOCATABLE :: Bd(:, :)
  REAL(DFP) :: expected(n, n)
  INTEGER(I4B) :: jj

  DO jj = 1, n
    expected(:, perm(jj)) = Ad(:, jj)
  END DO
  matOut = PermuteColumn(obj=mat, PERM=perm)
  Bd = matOut
  CALL OK(MAXVAL(ABS(Bd - expected)) .LT. tol, "PermuteColumn: values")
  CALL OK(matOut%csr%nnz .EQ. mat%csr%nnz, "PermuteColumn: nnz")
  CALL DEALLOCATE(matOut)
END BLOCK

! Test 2: identity permutation
BLOCK
  TYPE(CSRMatrix_) :: matOut
  REAL(DFP), ALLOCATABLE :: Bd(:, :)

  matOut = PermuteColumn(obj=mat, PERM=[1, 2, 3, 4])
  Bd = matOut
  CALL OK(MAXVAL(ABS(Bd - Ad)) .LT. tol, "PermuteColumn: identity")
  CALL DEALLOCATE(matOut)
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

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

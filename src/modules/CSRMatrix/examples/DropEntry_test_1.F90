!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: DropEntry removes small entries of a CSRMatrix
!
! Description:
!   Small entries of a 4 by 4 matrix are dropped into a new matrix.
!   With option 1 (default) an entry is kept if |a(i,j)| > droptol.
!   With option 3 an entry is kept if |a(i,j)| > droptol times the
!   largest |a(i,k)| of its row. The input matrix is not changed.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: DropEntry
USE CSRMatrix_Method, ONLY: Initiate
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
TYPE(CSRMatrix_) :: mat

CALL InitiateCSR(mat, Ad)

! Test 1: option 1 (default), absolute drop tolerance 5.5
BLOCK
  TYPE(CSRMatrix_) :: matOut
  REAL(DFP), ALLOCATABLE :: Bd(:, :)
  REAL(DFP) :: expected(n, n)

  expected = MERGE(Ad, 0.0_DFP, ABS(Ad) .GT. 5.5_DFP)
  CALL DropEntry(objIn=mat, objOut=matOut, droptol=5.5_DFP)
  Bd = matOut
  CALL OK(MAXVAL(ABS(Bd - expected)) .LT. tol, "DropEntry 1: values")
  CALL OK(matOut%csr%nnz .EQ. 5, "DropEntry 1: nnz")
  CALL OK(matOut%csr%nrow .EQ. n .AND. matOut%csr%ncol .EQ. n, &
          "DropEntry 1: nrow, ncol")
  CALL DEALLOCATE(matOut)
END BLOCK

! Test 2: option 3, tolerance relative to the largest entry of the row
BLOCK
  TYPE(CSRMatrix_) :: matOut
  REAL(DFP), ALLOCATABLE :: Bd(:, :)
  REAL(DFP) :: expected(n, n)
  INTEGER(I4B) :: ii

  DO ii = 1, n
    expected(ii, :) = MERGE(Ad(ii, :), 0.0_DFP, &
                            ABS(Ad(ii, :)) .GT. &
                            0.5_DFP * MAXVAL(ABS(Ad(ii, :))))
  END DO
  CALL DropEntry(objIn=mat, objOut=matOut, droptol=0.5_DFP, option=3)
  Bd = matOut
  CALL OK(MAXVAL(ABS(Bd - expected)) .LT. tol, "DropEntry 3: values")
  CALL OK(matOut%csr%nnz .EQ. COUNT(expected .NE. 0.0_DFP), &
          "DropEntry 3: nnz")
  CALL DEALLOCATE(matOut)
END BLOCK

! Test 3: the input matrix is not changed
BLOCK
  REAL(DFP), ALLOCATABLE :: Bd(:, :)
  Bd = mat
  CALL OK(MAXVAL(ABS(Bd - Ad)) .LT. tol, "DropEntry: input unchanged")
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

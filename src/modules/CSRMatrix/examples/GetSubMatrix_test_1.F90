!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetSubMatrix keeps the entries of the selected columns
!
! Description:
!   The 4x4 matrix below has 10 nonzero entries.
!
!   | 1  2  0  3  |
!   | 0  4  5  0  |
!   | 6  0  7  8  |
!   | 0  9  0  10 |
!
!   GetSubMatrix(obj, cols, submat, subIndices) copies the entries in
!   columns 2 and 4 into submat. submat keeps the size and the row and
!   column numbers of obj. subIndices(k) is the position in obj%A of
!   the k-th entry of submat.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetSubMatrix
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: Ad(n, n) = RESHAPE(REAL([ &
                        1, 0, 6, 0, &
                        2, 4, 0, 9, &
                        0, 5, 7, 0, &
                        3, 0, 8, 10], DFP), [n, n])
!! the matrix, given column by column
TYPE(CSRMatrix_) :: mat

CALL InitiateCSR(mat, Ad)

! Test 1: columns 2 and 4
BLOCK
  TYPE(CSRMatrix_) :: submat
  INTEGER(I4B), ALLOCATABLE :: subIndices(:)

  CALL GetSubMatrix(obj=mat, cols=[2, 4], submat=submat, &
                    subIndices=subIndices)

  CALL OK(submat%csr%nrow .EQ. n, "cols 2 and 4: nrow")
  CALL OK(submat%csr%ncol .EQ. n, "cols 2 and 4: ncol")
  CALL OK(submat%csr%nnz .EQ. 6, "cols 2 and 4: nnz")
  CALL OK(SIZE(subIndices) .EQ. 6, "cols 2 and 4: size of subIndices")
  CALL OK(ALL(subIndices .EQ. [2, 3, 4, 8, 9, 10]), &
          "cols 2 and 4: subIndices")
  CALL OK(ALL(submat%csr%IA .EQ. [1, 3, 4, 5, 7]), "cols 2 and 4: IA")
  CALL OK(ALL(submat%csr%JA .EQ. [2, 4, 2, 4, 2, 4]), "cols 2 and 4: JA")
  CALL OK(MAXVAL(ABS(submat%A - [2.0_DFP, 3.0_DFP, 4.0_DFP, 8.0_DFP, &
                                 9.0_DFP, 10.0_DFP])) .LT. tol, &
          "cols 2 and 4: A")

  CALL DEALLOCATE(submat)
END BLOCK

! Test 2: column 3 only; rows 1 and 4 have no entry
BLOCK
  TYPE(CSRMatrix_) :: submat
  INTEGER(I4B), ALLOCATABLE :: subIndices(:)

  CALL GetSubMatrix(obj=mat, cols=[3], submat=submat, &
                    subIndices=subIndices)

  CALL OK(submat%csr%nnz .EQ. 2, "col 3: nnz")
  CALL OK(ALL(subIndices .EQ. [5, 7]), "col 3: subIndices")
  CALL OK(ALL(submat%csr%IA .EQ. [1, 1, 2, 3, 3]), "col 3: IA")
  CALL OK(ALL(submat%csr%JA .EQ. [3, 3]), "col 3: JA")
  CALL OK(MAXVAL(ABS(submat%A - [5.0_DFP, 7.0_DFP])) .LT. tol, &
          "col 3: A")

  CALL DEALLOCATE(submat)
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

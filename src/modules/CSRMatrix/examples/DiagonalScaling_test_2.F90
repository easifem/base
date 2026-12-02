!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: DiagonalScaling with the diagonal of the matrix
!   (csrmat_DiagonalScaling_1)
!
! Description:
!   A small symmetric 4x4 matrix with diagonal [4, 9, 1, 16] is scaled
!   by its own diagonal D. The result is compared entry by entry with
!   the dense matrix scaled by hand:
!
!   - BOTH,  SQRT (default): D^(-1/2) A D^(-1/2); the diagonal becomes 1
!   - LEFT,  NONE: D^(-1) A; the diagonal becomes 1
!   - RIGHT, SQRT: A D^(-1/2)
!
!   The diagonal is read before any entry is changed, so the scaling
!   uses the original diagonal.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: DiagonalScaling
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: Ad(n, n) = RESHAPE(REAL([ &
                        4, 2, 0, 1, &
                        2, 9, 3, 0, &
                        0, 3, 1, -2, &
                        1, 0, -2, 16], DFP), [n, n])
!! symmetric matrix, given column by column
REAL(DFP), PARAMETER :: d(n) = [4.0_DFP, 9.0_DFP, 1.0_DFP, 16.0_DFP]
!! diagonal of Ad
REAL(DFP), PARAMETER :: sd(n) = [2.0_DFP, 3.0_DFP, 1.0_DFP, 4.0_DFP]
!! SQRT(d)

TYPE(CSRMatrix_) :: mat
REAL(DFP) :: expected(n, n)

! Test 1: BOTH, default operator (SQRT), unit diagonal
BLOCK
  CALL InitiateCSR(mat, Ad)
  CALL DiagonalScaling(obj=mat, side="BOTH")
  expected = Ad / SPREAD(sd, 2, n) / SPREAD(sd, 1, n)
  CALL OK(MaxDiff(mat, expected) .LT. tol, "BOTH, SQRT: D^-1/2 A D^-1/2")
  CALL OK(ABS(Entry(mat, 2, 2) - 1.0_DFP) .LT. tol, &
          "BOTH, SQRT: unit diagonal")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: LEFT, NONE, unit diagonal
BLOCK
  CALL InitiateCSR(mat, Ad)
  CALL DiagonalScaling(obj=mat, side="LEFT", OPERATOR="NONE")
  expected = Ad / SPREAD(d, 2, n)
  CALL OK(MaxDiff(mat, expected) .LT. tol, "LEFT, NONE: D^-1 A")
  CALL OK(ABS(Entry(mat, 4, 4) - 1.0_DFP) .LT. tol, &
          "LEFT, NONE: unit diagonal")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 3: RIGHT, SQRT
BLOCK
  CALL InitiateCSR(mat, Ad)
  CALL DiagonalScaling(obj=mat, side="Right", OPERATOR="SQRT")
  expected = Ad / SPREAD(sd, 1, n)
  CALL OK(MaxDiff(mat, expected) .LT. tol, "RIGHT, SQRT: A D^-1/2")
  CALL DEALLOCATE(mat)
END BLOCK

CONTAINS

! CSR matrix with the nonzero entries of a dense matrix
SUBROUTINE InitiateCSR(obj, dense)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: dense(:, :)

  REAL(DFP) :: A(SIZE(dense))
  INTEGER(I4B) :: IA(SIZE(dense, 1) + 1), JA(SIZE(dense)), i, j, nnz

  nnz = 0
  IA(1) = 1
  DO i = 1, SIZE(dense, 1)
    DO j = 1, SIZE(dense, 2)
      IF (dense(i, j) .NE. 0.0_DFP) THEN
        nnz = nnz + 1
        A(nnz) = dense(i, j)
        JA(nnz) = j
      END IF
    END DO
    IA(i + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE InitiateCSR

! Largest difference between the stored entries and a dense matrix
FUNCTION MaxDiff(obj, dense) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: dense(:, :)
  REAL(DFP) :: ans

  INTEGER(I4B) :: i, kk

  ans = 0.0_DFP
  DO i = 1, SIZE(dense, 1)
    DO kk = obj%csr%IA(i), obj%csr%IA(i + 1) - 1
      ans = MAX(ans, ABS(obj%A(kk) - dense(i, obj%csr%JA(kk))))
    END DO
  END DO
END FUNCTION MaxDiff

! Stored entry (row, col), zero if it is not stored
FUNCTION Entry(obj, row, col) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: row
  INTEGER(I4B), INTENT(IN) :: col
  REAL(DFP) :: ans

  INTEGER(I4B) :: kk

  ans = 0.0_DFP
  DO kk = obj%csr%IA(row), obj%csr%IA(row + 1) - 1
    IF (obj%csr%JA(kk) .EQ. col) ans = obj%A(kk)
  END DO
END FUNCTION Entry

END PROGRAM main

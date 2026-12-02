!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: DiagonalScaling with a given diagonal (csrmat_DiagonalScaling_2)
!
! Description:
!   A small non-symmetric 4x4 matrix is scaled by a given vector d.
!   Each side (LEFT, RIGHT, BOTH) is checked with each operator
!   (SQRT, NONE). The result is compared entry by entry with the dense
!   matrix scaled by hand:
!
!   - LEFT,  SQRT: A(i,j) / SQRT(|d(i)|)
!   - LEFT,  NONE: A(i,j) / d(i)
!   - RIGHT, SQRT: A(i,j) / SQRT(|d(j)|)
!   - RIGHT, NONE: A(i,j) / d(j)
!   - BOTH,  SQRT: A(i,j) / SQRT(|d(i) * d(j)|)
!   - BOTH,  NONE: A(i,j) / (d(i) * d(j))
!
!   d has a negative entry, so the absolute value used by SQRT is
!   checked too. The default operator (SQRT) and a lower-case side are
!   checked as well.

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
                        2, 1, 0, 3, &
                        -1, 5, 2, 0, &
                        0, 4, 6, 1, &
                        7, 0, -2, 8], DFP), [n, n])
!! non-symmetric matrix, given column by column
REAL(DFP), PARAMETER :: d(n) = [4.0_DFP, -9.0_DFP, 1.0_DFP, 16.0_DFP]
!! scaling vector; the entries are squares, so SQRT is exact
REAL(DFP), PARAMETER :: sd(n) = [2.0_DFP, 3.0_DFP, 1.0_DFP, 4.0_DFP]
!! SQRT(ABS(d))

TYPE(CSRMatrix_) :: mat
REAL(DFP) :: expected(n, n)

! Test 1: LEFT, SQRT; row i is divided by SQRT(|d(i)|)
BLOCK
  CALL InitiateCSR(mat, Ad)
  CALL DiagonalScaling(obj=mat, side="LEFT", diag=d, OPERATOR="SQRT")
  expected = Ad / SPREAD(sd, 2, n)
  CALL OK(MaxDiff(mat, expected) .LT. tol, "LEFT, SQRT")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: LEFT, NONE; row i is divided by d(i)
BLOCK
  CALL InitiateCSR(mat, Ad)
  CALL DiagonalScaling(obj=mat, side="LEFT", diag=d, OPERATOR="NONE")
  expected = Ad / SPREAD(d, 2, n)
  CALL OK(MaxDiff(mat, expected) .LT. tol, "LEFT, NONE")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 3: RIGHT, SQRT; column j is divided by SQRT(|d(j)|)
BLOCK
  CALL InitiateCSR(mat, Ad)
  CALL DiagonalScaling(obj=mat, side="RIGHT", diag=d, OPERATOR="SQRT")
  expected = Ad / SPREAD(sd, 1, n)
  CALL OK(MaxDiff(mat, expected) .LT. tol, "RIGHT, SQRT")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 4: RIGHT, NONE; column j is divided by d(j)
BLOCK
  CALL InitiateCSR(mat, Ad)
  CALL DiagonalScaling(obj=mat, side="RIGHT", diag=d, OPERATOR="NONE")
  expected = Ad / SPREAD(d, 1, n)
  CALL OK(MaxDiff(mat, expected) .LT. tol, "RIGHT, NONE")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 5: BOTH, SQRT; entry (i, j) is divided by SQRT(|d(i) d(j)|)
BLOCK
  CALL InitiateCSR(mat, Ad)
  CALL DiagonalScaling(obj=mat, side="BOTH", diag=d, OPERATOR="SQRT")
  expected = Ad / SPREAD(sd, 2, n) / SPREAD(sd, 1, n)
  CALL OK(MaxDiff(mat, expected) .LT. tol, "BOTH, SQRT")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 6: BOTH, NONE; entry (i, j) is divided by d(i) d(j)
BLOCK
  CALL InitiateCSR(mat, Ad)
  CALL DiagonalScaling(obj=mat, side="BOTH", diag=d, OPERATOR="NONE")
  expected = Ad / SPREAD(d, 2, n) / SPREAD(d, 1, n)
  CALL OK(MaxDiff(mat, expected) .LT. tol, "BOTH, NONE")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 7: default operator is SQRT, side in lower case
BLOCK
  CALL InitiateCSR(mat, Ad)
  CALL DiagonalScaling(obj=mat, side="both", diag=d)
  expected = Ad / SPREAD(sd, 2, n) / SPREAD(sd, 1, n)
  CALL OK(MaxDiff(mat, expected) .LT. tol, &
          "default operator, side in lower case")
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

END PROGRAM main

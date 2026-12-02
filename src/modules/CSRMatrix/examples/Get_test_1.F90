!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Get(obj, i, j) returns the entry (i,j) of a CSRMatrix
!
! Description:
!   Every entry of a 4 by 4 matrix is read with Get(obj, i, j) and
!   compared with the dense matrix. Entries outside the pattern
!   return 0.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Get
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

! Test 1: some stored entries
BLOCK
  CALL OK(ABS(Get(mat, 2, 3) - 5.0_DFP) .LT. tol, "Get: (2,3)")
  CALL OK(ABS(Get(mat, 4, 1) - 9.0_DFP) .LT. tol, "Get: (4,1)")
  CALL OK(ABS(Get(mat, 4, 4) - 10.0_DFP) .LT. tol, "Get: (4,4)")
END BLOCK

! Test 2: entries outside the pattern are zero
BLOCK
  CALL OK(Get(mat, 1, 4) .EQ. 0.0_DFP, "Get: (1,4) not stored")
  CALL OK(Get(mat, 3, 1) .EQ. 0.0_DFP, "Get: (3,1) not stored")
END BLOCK

! Test 3: all entries match the dense matrix
BLOCK
  INTEGER(I4B) :: ii, jj
  REAL(DFP) :: err

  err = 0.0_DFP
  DO jj = 1, n
    DO ii = 1, n
      err = MAX(err, ABS(Get(mat, ii, jj) - Ad(ii, jj)))
    END DO
  END DO
  CALL OK(err .LT. tol, "Get: all entries")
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

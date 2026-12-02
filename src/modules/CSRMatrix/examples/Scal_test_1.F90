!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Scal multiplies every stored entry of a CSRMatrix by a scalar
!
! Description:
!   A 4 by 4 matrix is scaled by 2 and by 0. The dense copy of the
!   result is compared with the scaled dense matrix.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Scal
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
REAL(DFP), ALLOCATABLE :: Bd(:, :)

CALL InitiateCSR(mat, Ad)

! Test 1: scale by 2
BLOCK
  CALL Scal(mat, 2.0_DFP)
  Bd = mat
  CALL OK(MAXVAL(ABS(Bd - 2.0_DFP * Ad)) .LT. tol, "Scal: a = 2")
END BLOCK

! Test 2: scale by 0 keeps the pattern, all values are zero
BLOCK
  CALL Scal(mat, 0.0_DFP)
  CALL OK(ALL(mat%A .EQ. 0.0_DFP), "Scal: a = 0, values")
  CALL OK(SIZE(mat%A) .EQ. 10, "Scal: a = 0, pattern kept")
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

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Copy makes an independent copy of a CSRMatrix
!
! Description:
!   A 4 by 4 matrix is copied. The copy must hold the same pattern and
!   values. Changing the copy must not change the original.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: Copy
USE CSRMatrix_Method, ONLY: DEALLOCATE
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
TYPE(CSRMatrix_) :: mat, mat2
REAL(DFP), ALLOCATABLE :: Bd(:, :)

CALL InitiateCSR(mat, Ad)
CALL Copy(From=mat, To=mat2)

! Test 1: the copy has the same pattern and values
BLOCK
  CALL OK(mat2%csr%nnz .EQ. mat%csr%nnz, "Copy: nnz")
  CALL OK(mat2%csr%nrow .EQ. n .AND. mat2%csr%ncol .EQ. n, &
          "Copy: nrow, ncol")
  CALL OK(ALL(mat2%csr%IA .EQ. mat%csr%IA), "Copy: IA")
  CALL OK(ALL(mat2%csr%JA .EQ. mat%csr%JA), "Copy: JA")
  Bd = mat2
  CALL OK(MAXVAL(ABS(Bd - Ad)) .LT. tol, "Copy: values")
END BLOCK

! Test 2: the copy does not share memory with the original
BLOCK
  mat2%A = 0.0_DFP
  Bd = mat
  CALL OK(MAXVAL(ABS(Bd - Ad)) .LT. tol, "Copy: original unchanged")
END BLOCK

CALL DEALLOCATE(mat)
CALL DEALLOCATE(mat2)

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

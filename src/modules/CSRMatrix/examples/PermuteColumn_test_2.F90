!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: PermuteColumn sorts the rows and updates idiag
!
! Description:
!   A 4 by 4 matrix with stored diagonal positions is permuted with
!   PERM = [4, 3, 2, 1]. The rows of the result must be sorted, so Get
!   finds every entry. idiag must point to the new diagonal entries.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Get
USE CSRMatrix_Method, ONLY: GetDiagonal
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
INTEGER(I4B), PARAMETER :: perm(n) = [4, 3, 2, 1]
TYPE(CSRMatrix_) :: mat, matOut
REAL(DFP), ALLOCATABLE :: diag(:)
REAL(DFP) :: expected(n, n)
INTEGER(I4B) :: ii

DO ii = 1, n
  expected(:, perm(ii)) = Ad(:, ii)
END DO

CALL InitiateCSR(mat, Ad)
CALL GetDiagonal(obj=mat, diag=diag)
matOut = PermuteColumn(obj=mat, PERM=perm)

! Test 1: rows are sorted and Get finds the entries
BLOCK
  LOGICAL :: isok

  isok = .TRUE.
  DO ii = 1, n
    IF (ANY(matOut%csr%JA(matOut%csr%IA(ii):matOut%csr%IA(ii + 1) - 2) &
            .GE. matOut%csr%JA(matOut%csr%IA(ii) + 1: &
                               matOut%csr%IA(ii + 1) - 1))) THEN
      isok = .FALSE.
    END IF
  END DO
  CALL OK(isok .AND. matOut%csr%isSorted, "PermuteColumn: rows sorted")
  CALL OK(ABS(Get(matOut, 1, 3) - 2.0_DFP) .LT. tol, &
          "PermuteColumn: Get(1, 3)")
  CALL OK(ABS(Get(matOut, 3, 1) - 8.0_DFP) .LT. tol, &
          "PermuteColumn: Get(3, 1)")
END BLOCK

! Test 2: idiag points to the new diagonal entries
BLOCK
  CALL GetDiagonal(obj=matOut, diag=diag)
  CALL OK(MAXVAL(ABS(diag - [(expected(ii, ii), ii=1, n)])) .LT. tol, &
          "PermuteColumn: diagonal")
END BLOCK

CALL DEALLOCATE(matOut)
CALL DEALLOCATE(mat)

CONTAINS

! CSR matrix with the nonzero entries of a dense matrix
SUBROUTINE InitiateCSR(obj, dense)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: dense(:, :)

  REAL(DFP) :: A(SIZE(dense))
  INTEGER(I4B) :: IA(SIZE(dense, 1) + 1), JA(SIZE(dense)), irow, jcol, nnz

  nnz = 0
  IA(1) = 1
  DO irow = 1, SIZE(dense, 1)
    DO jcol = 1, SIZE(dense, 2)
      IF (dense(irow, jcol) .NE. 0.0_DFP) THEN
        nnz = nnz + 1
        A(nnz) = dense(irow, jcol)
        JA(nnz) = jcol
      END IF
    END DO
    IA(irow + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE InitiateCSR

END PROGRAM main

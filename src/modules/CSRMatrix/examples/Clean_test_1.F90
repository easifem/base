!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Clean removes duplicate (and zero) entries of a CSRMatrix
!
! Description:
!   A 3 by 3 matrix is built from CSR arrays in which (1,1) and (3,3)
!   are stored twice and (2,3) is stored with the value 0.
!   Clean with the default ExtraOption (1) adds the duplicates and
!   removes the zero entry. Clean with ExtraOption = 3 adds the
!   duplicates and sorts the column indices of each row.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: Clean
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: expected(n, n) = RESHAPE([ &
                        3.0_DFP, 0.0_DFP, 0.0_DFP, &
                        0.0_DFP, 4.0_DFP, 0.0_DFP, &
                        5.0_DFP, 0.0_DFP, 7.0_DFP], &
                        [n, n], ORDER=[2, 1])
!! matrix after cleaning, given row by row

! Test 1: default ExtraOption = 1, duplicates and zeros are removed
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP), ALLOCATABLE :: Bd(:, :)

  CALL InitiateDirty(mat)
  CALL Clean(mat)
  Bd = mat
  CALL OK(MAXVAL(ABS(Bd - expected)) .LT. tol, "Clean option 1: values")
  CALL OK(mat%csr%IA(n + 1) - 1 .EQ. 4, "Clean option 1: IA")
  CALL OK(mat%csr%nnz .EQ. 4, "Clean option 1: nnz")
  CALL OK(SIZE(mat%A) .EQ. 4, "Clean option 1: SIZE(A)")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: ExtraOption = 3, duplicates removed, columns sorted
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP), ALLOCATABLE :: Bd(:, :)
  INTEGER(I4B) :: ii

  CALL InitiateDirty(mat)
  CALL Clean(mat, ExtraOption=3)
  Bd = mat
  CALL OK(MAXVAL(ABS(Bd - expected)) .LT. tol, "Clean option 3: values")
  DO ii = 1, n
    CALL OK(IsSortedRow(mat, ii), "Clean option 3: row sorted")
  END DO
  CALL DEALLOCATE(mat)
END BLOCK

CONTAINS

! (1,1) = 1 + 2, (2,2) = 4, (2,3) = 0, (3,1) = 5, (3,3) = 6 + 1
SUBROUTINE InitiateDirty(obj)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj

  CALL Initiate(obj=obj, &
                A=[1.0_DFP, 2.0_DFP, 4.0_DFP, 0.0_DFP, 5.0_DFP, &
                   6.0_DFP, 1.0_DFP], &
                IA=[1, 3, 5, 8], &
                JA=[1, 1, 2, 3, 1, 3, 3])
END SUBROUTINE InitiateDirty

! True if the column indices of row irow increase strictly
FUNCTION IsSortedRow(obj, irow) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: irow
  LOGICAL :: ans

  INTEGER(I4B) :: kk

  ans = .TRUE.
  DO kk = obj%csr%IA(irow), obj%csr%IA(irow + 1) - 2
    IF (obj%csr%JA(kk) .GE. obj%csr%JA(kk + 1)) ans = .FALSE.
  END DO
END FUNCTION IsSortedRow

END PROGRAM main

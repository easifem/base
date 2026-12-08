!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: ColumnSORT updates idiag
!
! Description:
!   The 3 by 3 matrix [1 2 0; 0 3 0; 4 0 5] is stored with rows 1 and
!   3 in reverse column order, and idiag points to its diagonal
!   entries. After ColumnSORT, idiag must point to the diagonal
!   entries at their new positions.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ColumnSORT
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetDiagonal
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: mat
REAL(DFP), ALLOCATABLE :: diag(:)

CALL Initiate(obj=mat, &
              A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP], &
              IA=[1, 3, 4, 6], JA=[1, 2, 2, 1, 3])
CALL GetDiagonal(obj=mat, diag=diag)

! Reverse rows 1 and 3, and keep idiag consistent with them
mat%A = [2.0_DFP, 1.0_DFP, 3.0_DFP, 5.0_DFP, 4.0_DFP]
mat%csr%JA = [2, 1, 2, 3, 1]
mat%csr%idiag = [2, 3, 4]
mat%csr%isSorted = .FALSE.

CALL ColumnSORT(mat)

! Test 1: rows are sorted
BLOCK
  CALL OK(ALL(mat%csr%JA .EQ. [1, 2, 2, 1, 3]), "ColumnSORT: JA")
END BLOCK

! Test 2: idiag points to the diagonal entries
BLOCK
  CALL OK(ALL(mat%csr%idiag .EQ. [1, 3, 5]), "ColumnSORT: idiag")
  CALL GetDiagonal(obj=mat, diag=diag)
  CALL OK(MAXVAL(ABS(diag - [1.0_DFP, 3.0_DFP, 5.0_DFP])) .LT. tol, &
          "ColumnSORT: diagonal")
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main

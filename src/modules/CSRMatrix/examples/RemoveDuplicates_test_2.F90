!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: RemoveDuplicates updates nnz, array sizes and idiag
!
! Description:
!   A 3 by 3 matrix stores (1,1) and (3,3) twice. The positions of the
!   diagonal entries are stored (GetDiagonal) before RemoveDuplicates.
!   Afterwards nnz, SIZE(JA) and SIZE(A) must be 4, and idiag must
!   point to the merged diagonal entries.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetDiagonal
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: RemoveDuplicates
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: mat
REAL(DFP), ALLOCATABLE :: diag(:)

! (1,1) = 1 + 2, (2,2) = 4, (3,1) = 5, (3,3) = 6 + 1
CALL Initiate(obj=mat, &
              A=[1.0_DFP, 2.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, 1.0_DFP], &
              IA=[1, 3, 4, 7], &
              JA=[1, 1, 2, 1, 3, 3])
CALL GetDiagonal(obj=mat, diag=diag)
CALL RemoveDuplicates(mat)

! Test 1: nnz and the array sizes follow IA
BLOCK
  CALL OK(mat%csr%nnz .EQ. mat%csr%IA(4) - 1, &
          "RemoveDuplicates: nnz = IA(nrow + 1) - 1")
  CALL OK(SIZE(mat%csr%JA) .EQ. 4, "RemoveDuplicates: SIZE(JA)")
  CALL OK(SIZE(mat%A) .EQ. 4, "RemoveDuplicates: SIZE(A)")
END BLOCK

! Test 2: idiag points to the merged diagonal entries
BLOCK
  CALL OK(ALL(mat%csr%idiag .EQ. [1, 2, 4]), "RemoveDuplicates: idiag")
  CALL GetDiagonal(obj=mat, diag=diag)
  CALL OK(MAXVAL(ABS(diag - [3.0_DFP, 4.0_DFP, 7.0_DFP])) .LT. tol, &
          "RemoveDuplicates: diagonal")
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main

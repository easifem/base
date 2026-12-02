!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Size of a CSR matrix
!
! Description:
!   A 3 x 4 matrix is built from IA, JA and A. Size with dims = 1
!   returns the number of rows, with dims = 2 the number of columns,
!   and without dims the number of rows times the number of columns.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Size
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat

!   | 1 0 0 2 |
!   | 0 3 0 0 |
!   | 0 0 4 0 |
CALL Initiate(obj=mat, A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], &
              IA=[1, 3, 4, 5], JA=[1, 4, 2, 3], ncol=4)

! Test 1: number of rows
CALL OK(Size(mat, 1) .EQ. 3, "Size: dims = 1 gives nrow")

! Test 2: number of columns
CALL OK(Size(mat, 2) .EQ. 4, "Size: dims = 2 gives ncol")

! Test 3: no dims, nrow * ncol
CALL OK(Size(mat) .EQ. 12, "Size: no dims gives nrow * ncol")

CALL DEALLOCATE(mat)
END PROGRAM main

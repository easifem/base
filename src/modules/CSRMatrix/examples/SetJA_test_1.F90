!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Set one column index in JA
!
! Description:
!   A 3 x 3 matrix is made from IA, JA and A. SetJA writes the column
!   index at position indx of obj%csr%JA (obj_SetJA). The test moves
!   the second stored entry of row 1 from column 2 to column 3. SetJA
!   does not check that the columns stay sorted or in range.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetJA
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat

! row 1: (1,1) (1,2); row 2: (2,2) (2,3); row 3: (3,3)
CALL Initiate(obj=mat, A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP], &
              IA=[1, 3, 5, 6], JA=[1, 2, 2, 3, 3])

! Test 1: position 2 gets column 3
BLOCK
  CALL SetJA(obj=mat, indx=2, VALUE=3)
  CALL OK(ALL(mat%csr%JA .EQ. [1, 3, 2, 3, 3]), "SetJA(obj, indx, value)")
END BLOCK

! Test 2: the last position
BLOCK
  CALL SetJA(obj=mat, indx=5, VALUE=1)
  CALL OK(mat%csr%JA(5) .EQ. 1, "SetJA(obj, indx = nnz, value)")
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Set one entry of the row pointer IA
!
! Description:
!   A 3 x 3 matrix is made from IA, JA and A. SetIA writes one entry of
!   obj%csr%IA (obj_SetIA). The test moves the start of row 3 so that
!   entry (2, 3) moves from row 2 to row 3, and checks the other
!   entries of IA. SetIA does not check that IA stays valid.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetIA
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat

! row 1: (1,1) (1,2); row 2: (2,2) (2,3); row 3: (3,3)
CALL Initiate(obj=mat, A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP], &
              IA=[1, 3, 5, 6], JA=[1, 2, 2, 3, 3])

! Test 1: row 3 starts at position 4
BLOCK
  CALL SetIA(obj=mat, irow=3, VALUE=4)
  CALL OK(ALL(mat%csr%IA .EQ. [1, 3, 4, 6]), "SetIA(obj, irow, value)")
END BLOCK

! Test 2: the last entry IA(nrow + 1)
BLOCK
  CALL SetIA(obj=mat, irow=4, VALUE=5)
  CALL OK(mat%csr%IA(4) .EQ. 5, "SetIA(obj, irow = nrow + 1, value)")
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main

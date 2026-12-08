!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Shape of a CSR matrix
!
! Description:
!   A 3 x 4 matrix is built from IA, JA and A. Shape returns
!   [nrow, ncol]. A square 3 x 3 matrix returns [3, 3].

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Shape
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat

! Test 1: rectangular matrix, 3 rows and 4 columns
!   | 1 0 0 2 |
!   | 0 3 0 0 |
!   | 0 0 4 0 |
BLOCK
  INTEGER(I4B) :: s(2)

  CALL Initiate(obj=mat, A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], &
                IA=[1, 3, 4, 5], JA=[1, 4, 2, 3], ncol=4)
  s = Shape(mat)
  CALL OK(ALL(s .EQ. [3, 4]), "Shape: 3 x 4 matrix")
END BLOCK

! Test 2: square matrix, ncol is not given
BLOCK
  INTEGER(I4B) :: s(2)

  CALL Initiate(obj=mat, A=[1.0_DFP, 2.0_DFP, 3.0_DFP], &
                IA=[1, 2, 3, 4], JA=[1, 2, 3])
  s = Shape(mat)
  CALL OK(ALL(s .EQ. [3, 3]), "Shape: 3 x 3 matrix")
END BLOCK

CALL DEALLOCATE(mat)
END PROGRAM main

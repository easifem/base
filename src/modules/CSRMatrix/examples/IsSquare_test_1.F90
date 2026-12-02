!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: IsSquare and IsRectangle of a CSR matrix
!
! Description:
!   A 3 by 3 matrix is square and not rectangular. A 2 by 3 matrix
!   (ncol given to Initiate) is rectangular and not square.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: IsRectangle
USE CSRMatrix_Method, ONLY: IsSquare
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a 3 by 3 matrix is square
BLOCK
  TYPE(CSRMatrix_) :: mat

  ! | 1 . . |
  ! | . 2 . |
  ! | . . 3 |
  CALL Initiate(obj=mat, A=[1.0_DFP, 2.0_DFP, 3.0_DFP], &
                IA=[1_I4B, 2_I4B, 3_I4B, 4_I4B], JA=[1_I4B, 2_I4B, 3_I4B])

  CALL OK(IsSquare(mat), "3 by 3: IsSquare is true")
  CALL OK(.NOT. IsRectangle(mat), "3 by 3: IsRectangle is false")

  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: a 2 by 3 matrix is rectangular
BLOCK
  TYPE(CSRMatrix_) :: mat

  ! | 1 . 2 |
  ! | . 3 . |
  CALL Initiate(obj=mat, A=[1.0_DFP, 2.0_DFP, 3.0_DFP], &
                IA=[1_I4B, 3_I4B, 4_I4B], JA=[1_I4B, 3_I4B, 2_I4B], &
                ncol=3_I4B)

  CALL OK(.NOT. IsSquare(mat), "2 by 3: IsSquare is false")
  CALL OK(IsRectangle(mat), "2 by 3: IsRectangle is true")

  CALL DEALLOCATE(mat)
END BLOCK

END PROGRAM main

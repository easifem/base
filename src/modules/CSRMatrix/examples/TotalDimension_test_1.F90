!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: TotalDimension and SetTotalDimension of a CSR matrix
!
! Description:
!   A new matrix has total dimension 2. SetTotalDimension changes it,
!   and TotalDimension returns the new value. Initiate sets it back
!   to 2.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetTotalDimension
USE CSRMatrix_Method, ONLY: TotalDimension
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat

CALL Initiate(obj=mat, ncol=3, nrow=3)

! Test 1: default value after Initiate
CALL OK(TotalDimension(mat) .EQ. 2, "TotalDimension: 2 after Initiate")

! Test 2: SetTotalDimension changes the value
CALL SetTotalDimension(mat, 3)
CALL OK(TotalDimension(mat) .EQ. 3, "SetTotalDimension: set to 3")

! Test 3: Initiate sets the value back to 2
CALL Initiate(obj=mat, ncol=3, nrow=3)
CALL OK(TotalDimension(mat) .EQ. 2, &
        "TotalDimension: 2 after a new Initiate")

CALL DEALLOCATE(mat)
END PROGRAM main

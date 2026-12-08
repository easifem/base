!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Set one stored value by its position in A
!
! Description:
!   A 3 x 3 tridiagonal matrix is made from IA, JA and A. SetSingleValue
!   writes one value at position indx of the stored values obj%A
!   (obj_SetSingleValue). The other values must not change.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetSingleValue
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: A0(7) = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, &
                                 5.0_DFP, 6.0_DFP, 7.0_DFP]
TYPE(CSRMatrix_) :: mat

CALL Initiate(obj=mat, A=A0, IA=[1, 3, 6, 8], &
              JA=[1, 2, 1, 2, 3, 2, 3])

! Test 1: the value at position 4 (entry (2, 2)) is set
BLOCK
  CALL SetSingleValue(obj=mat, indx=4, VALUE=-4.0_DFP)
  CALL OK(ABS(mat%A(4) + 4.0_DFP) .LT. tol, &
          "SetSingleValue(obj, indx, value)")
  CALL OK(ALL(ABS(mat%A([1, 2, 3, 5, 6, 7]) &
                  - A0([1, 2, 3, 5, 6, 7])) .LT. tol), &
          "SetSingleValue(obj, indx, value): other values")
END BLOCK

! Test 2: the first and the last positions
BLOCK
  CALL SetSingleValue(obj=mat, indx=1, VALUE=10.0_DFP)
  CALL SetSingleValue(obj=mat, indx=7, VALUE=70.0_DFP)
  CALL OK(ABS(mat%A(1) - 10.0_DFP) .LT. tol &
          .AND. ABS(mat%A(7) - 70.0_DFP) .LT. tol, &
          "SetSingleValue(obj, indx, value): first and last")
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main

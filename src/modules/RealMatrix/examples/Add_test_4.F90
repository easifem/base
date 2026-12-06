!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing Add of diagonals of a rectangular RealMatrix_

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: MATRIX_DIAGONAL
USE RealMatrix_Method, ONLY: Add
USE RealMatrix_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: add to the main diagonal of a 3 x 2 matrix (length 2)
BLOCK
  TYPE(RealMatrix_) :: obj
  CALL Initiate(obj, [3_I4B, 2_I4B])
  CALL Add(obj, val=[1.0_DFP, 2.0_DFP, 9.0_DFP], indx=0_I4B, &
           extraOption=MATRIX_DIAGONAL, scale=1.0_DFP, op="+")
  CALL OK(obj%val(1, 1) .EQ. 1.0_DFP .AND. obj%val(2, 2) .EQ. 2.0_DFP, &
          "Add4: + main diagonal of 3 x 2")
  CALL OK(SUM(obj%val) .EQ. 3.0_DFP, "Add4: only 2 entries change")
END BLOCK

! Test 2: subtract from the first sub-diagonal of a 2 x 3 matrix
! (length 1)
BLOCK
  TYPE(RealMatrix_) :: obj
  CALL Initiate(obj, [2_I4B, 3_I4B])
  CALL Add(obj, val=[4.0_DFP, 9.0_DFP], indx=-1_I4B, &
           extraOption=MATRIX_DIAGONAL, scale=1.0_DFP, op="-")
  CALL OK(obj%val(2, 1) .EQ. -4.0_DFP, "Add4: - sub-diagonal of 2 x 3")
  CALL OK(SUM(obj%val) .EQ. -4.0_DFP, "Add4: only 1 entry changes")
END BLOCK

! Test 3: add to diagonals 0 and -1 of a 2 x 3 matrix
BLOCK
  TYPE(RealMatrix_) :: obj
  REAL(DFP) :: val(3, 2)
  CALL Initiate(obj, [2_I4B, 3_I4B])
  val(:, 1) = [1.0_DFP, 2.0_DFP, 9.0_DFP]
  val(:, 2) = [4.0_DFP, 9.0_DFP, 9.0_DFP]
  CALL Add(obj, val=val, indx=[0_I4B, -1_I4B], &
           extraOption=MATRIX_DIAGONAL, scale=1.0_DFP, op="+")
  CALL OK(obj%val(1, 1) .EQ. 1.0_DFP .AND. obj%val(2, 2) .EQ. 2.0_DFP &
          .AND. obj%val(2, 1) .EQ. 4.0_DFP, "Add5: + diagonals of 2 x 3")
  CALL OK(SUM(obj%val) .EQ. 7.0_DFP, "Add5: only 3 entries change")
END BLOCK

END PROGRAM main

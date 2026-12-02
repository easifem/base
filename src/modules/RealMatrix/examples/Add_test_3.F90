!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Add of several diagonals, rows or columns of
! RealMatrix_

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: MATRIX_COLUMN
USE GlobalData, ONLY: MATRIX_DIAGONAL
USE GlobalData, ONLY: MATRIX_ROW
USE RealMatrix_Method, ONLY: Add
USE RealMatrix_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealMatrix_) :: obj
REAL(DFP) :: base(3, 3)

! obj starts as 2 everywhere
base = 2.0_DFP

! Test 1: add to the main diagonal and the first super-diagonal
BLOCK
  REAL(DFP) :: val(3, 2)
  CALL Initiate(obj, base)
  val(:, 1) = [1.0_DFP, 1.0_DFP, 1.0_DFP]
  val(:, 2) = [5.0_DFP, 6.0_DFP, 0.0_DFP]
  CALL Add(obj, val=val, indx=[0_I4B, 1_I4B], &
           extraOption=MATRIX_DIAGONAL, scale=1.0_DFP, op="+")
  CALL OK(obj%val(1, 1) .EQ. 3.0_DFP .AND. obj%val(3, 3) .EQ. 3.0_DFP, &
          "Add5: + main diagonal")
  CALL OK(obj%val(1, 2) .EQ. 7.0_DFP .AND. obj%val(2, 3) .EQ. 8.0_DFP, &
          "Add5: + super-diagonal")
  CALL OK(obj%val(2, 1) .EQ. 2.0_DFP, "Add5: + sub-diagonal unchanged")
END BLOCK

! Test 2: subtract from rows 1 and 3
BLOCK
  REAL(DFP) :: val(2, 3)
  CALL Initiate(obj, base)
  val = 1.0_DFP
  CALL Add(obj, val=val, indx=[1_I4B, 3_I4B], extraOption=MATRIX_ROW, &
           scale=2.0_DFP, op="-")
  CALL OK(ALL(obj%val(1, :) .EQ. 0.0_DFP) .AND. &
          ALL(obj%val(3, :) .EQ. 0.0_DFP), "Add5: - rows 1 and 3")
  CALL OK(ALL(obj%val(2, :) .EQ. 2.0_DFP), "Add5: - row 2 unchanged")
END BLOCK

! Test 3: multiply column 2
BLOCK
  REAL(DFP) :: val(3, 1)
  CALL Initiate(obj, base)
  val(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL Add(obj, val=val, indx=[2_I4B], extraOption=MATRIX_COLUMN, &
           scale=1.0_DFP, op="*")
  CALL OK(ALL(obj%val(:, 2) .EQ. [2.0_DFP, 4.0_DFP, 6.0_DFP]), &
          "Add5: * column 2")
END BLOCK

! Test 4: divide the first sub-diagonal
BLOCK
  REAL(DFP) :: val(2, 1)
  CALL Initiate(obj, base)
  val(:, 1) = [2.0_DFP, 4.0_DFP]
  CALL Add(obj, val=val, indx=[-1_I4B], extraOption=MATRIX_DIAGONAL, &
           scale=1.0_DFP, op="/")
  CALL OK(obj%val(2, 1) .EQ. 1.0_DFP .AND. obj%val(3, 2) .EQ. 0.5_DFP, &
          "Add5: / sub-diagonal")
END BLOCK

END PROGRAM main

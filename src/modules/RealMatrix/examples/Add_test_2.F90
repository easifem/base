!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Add of a diagonal, a row or a column of RealMatrix_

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

! Test 1: add to the main diagonal
BLOCK
  CALL Initiate(obj, base)
  CALL Add(obj, val=[1.0_DFP, 2.0_DFP, 3.0_DFP], indx=0_I4B, &
           extraOption=MATRIX_DIAGONAL, scale=1.0_DFP, op="+")
  CALL OK(obj%val(1, 1) .EQ. 3.0_DFP .AND. obj%val(2, 2) .EQ. 4.0_DFP &
          .AND. obj%val(3, 3) .EQ. 5.0_DFP, "Add4: + main diagonal")
  CALL OK(obj%val(1, 2) .EQ. 2.0_DFP, "Add4: + off-diagonal unchanged")
END BLOCK

! Test 2: subtract from a row
BLOCK
  CALL Initiate(obj, base)
  CALL Add(obj, val=[1.0_DFP, 1.0_DFP, 1.0_DFP], indx=2_I4B, &
           extraOption=MATRIX_ROW, scale=2.0_DFP, op="-")
  CALL OK(ALL(obj%val(2, :) .EQ. 0.0_DFP), "Add4: - row 2")
  CALL OK(ALL(obj%val(1, :) .EQ. 2.0_DFP), "Add4: - row 1 unchanged")
END BLOCK

! Test 3: subtract from the first sub-diagonal
BLOCK
  CALL Initiate(obj, base)
  CALL Add(obj, val=[1.0_DFP, 2.0_DFP], indx=-1_I4B, &
           extraOption=MATRIX_DIAGONAL, scale=1.0_DFP, op="-")
  CALL OK(obj%val(2, 1) .EQ. 1.0_DFP .AND. obj%val(3, 2) .EQ. 0.0_DFP, &
          "Add4: - sub-diagonal")
END BLOCK

! Test 4: multiply a column
BLOCK
  CALL Initiate(obj, base)
  CALL Add(obj, val=[1.0_DFP, 2.0_DFP, 3.0_DFP], indx=3_I4B, &
           extraOption=MATRIX_COLUMN, scale=1.0_DFP, op="*")
  CALL OK(ALL(obj%val(:, 3) .EQ. [2.0_DFP, 4.0_DFP, 6.0_DFP]), &
          "Add4: * column 3")
END BLOCK

! Test 5: divide the first super-diagonal
BLOCK
  CALL Initiate(obj, base)
  CALL Add(obj, val=[2.0_DFP, 4.0_DFP], indx=1_I4B, &
           extraOption=MATRIX_DIAGONAL, scale=1.0_DFP, op="/")
  CALL OK(obj%val(1, 2) .EQ. 1.0_DFP .AND. obj%val(2, 3) .EQ. 0.5_DFP, &
          "Add4: / super-diagonal")
END BLOCK

! Test 6: an unknown op changes nothing
BLOCK
  CALL Initiate(obj, base)
  CALL Add(obj, val=[1.0_DFP, 1.0_DFP, 1.0_DFP], indx=1_I4B, &
           extraOption=MATRIX_ROW, scale=1.0_DFP, op="?")
  CALL OK(ALL(obj%val .EQ. 2.0_DFP), "Add4: unknown op")
END BLOCK

END PROGRAM main

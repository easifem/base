!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Add of RealMatrix_ with a 2D array, an entry or a block

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: Add
USE RealMatrix_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealMatrix_) :: obj
REAL(DFP) :: base(2, 2), val(2, 2)

! obj starts as 2 everywhere, val is 4 everywhere, scale is 0.5
base = 2.0_DFP
val = 4.0_DFP

! Test 1: obj = obj + scale * val
BLOCK
  CALL Initiate(obj, base)
  CALL Add(obj, val=val, scale=0.5_DFP, op="+")
  CALL OK(ALL(obj%val .EQ. 4.0_DFP), "Add1: op +")
END BLOCK

! Test 2: obj = obj - scale * val
BLOCK
  CALL Initiate(obj, base)
  CALL Add(obj, val=val, scale=0.5_DFP, op="-")
  CALL OK(ALL(obj%val .EQ. 0.0_DFP), "Add1: op -")
END BLOCK

! Test 3: obj = scale * obj * val
BLOCK
  CALL Initiate(obj, base)
  CALL Add(obj, val=val, scale=0.5_DFP, op="*")
  CALL OK(ALL(obj%val .EQ. 4.0_DFP), "Add1: op *")
END BLOCK

! Test 4: obj = obj / (scale * val)
BLOCK
  CALL Initiate(obj, base)
  CALL Add(obj, val=val, scale=0.5_DFP, op="/")
  CALL OK(ALL(obj%val .EQ. 1.0_DFP), "Add1: op /")
END BLOCK

! Test 5: add to one entry
BLOCK
  CALL Initiate(obj, base)
  CALL Add(obj, val=4.0_DFP, row=1_I4B, col=2_I4B, scale=0.5_DFP, &
           op="+")
  CALL OK(obj%val(1, 2) .EQ. 4.0_DFP, "Add2: entry")
  CALL OK(SUM(obj%val) .EQ. 10.0_DFP, "Add2: other entries unchanged")
END BLOCK

! Test 6: multiply one entry
BLOCK
  CALL Initiate(obj, base)
  CALL Add(obj, val=3.0_DFP, row=2_I4B, col=1_I4B, scale=2.0_DFP, &
           op="*")
  CALL OK(obj%val(2, 1) .EQ. 12.0_DFP, "Add2: op * on entry")
END BLOCK

! Test 7: subtract from a block given by rows and columns
BLOCK
  REAL(DFP) :: blk(2, 1)
  CALL Initiate(obj, base)
  blk = 1.0_DFP
  CALL Add(obj, val=blk, row=[1_I4B, 2_I4B], col=[2_I4B], &
           scale=1.0_DFP, op="-")
  CALL OK(ALL(obj%val(:, 2) .EQ. 1.0_DFP), "Add3: block column 2")
  CALL OK(ALL(obj%val(:, 1) .EQ. 2.0_DFP), "Add3: column 1 unchanged")
END BLOCK

! Test 8: divide a block given by rows and columns
BLOCK
  REAL(DFP) :: blk(1, 2)
  CALL Initiate(obj, base)
  blk = 2.0_DFP
  CALL Add(obj, val=blk, row=[2_I4B], col=[1_I4B, 2_I4B], &
           scale=0.5_DFP, op="/")
  CALL OK(ALL(obj%val(2, :) .EQ. 2.0_DFP), "Add3: op / on block")
END BLOCK

END PROGRAM main

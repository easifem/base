!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Get joins a 2 x 2 grid of blocks whose widths differ

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE RealMatrix_Method, ONLY: Get
USE RealMatrix_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: block column 1 is 1 wide, block column 2 is 2 wide
BLOCK
  TYPE(RealMatrix_) :: blocks(2, 2)
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: narrow(1, 1), wide(1, 2), expected(2, 3)

  narrow = 11.0_DFP
  CALL Initiate(blocks(1, 1), narrow)
  narrow = 21.0_DFP
  CALL Initiate(blocks(2, 1), narrow)
  wide = 12.0_DFP
  CALL Initiate(blocks(1, 2), wide)
  wide = 22.0_DFP
  CALL Initiate(blocks(2, 2), wide)

  ! expected = [11 12 12; 21 22 22]
  expected(1, :) = [11.0_DFP, 12.0_DFP, 12.0_DFP]
  expected(2, :) = [21.0_DFP, 22.0_DFP, 22.0_DFP]

  ans = Get(blocks, 1.0_DFP)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 3]), "Get7: shape, mixed widths")
  CALL OK(ALL(ans .EQ. expected), "Get7: values, mixed widths")
END BLOCK

END PROGRAM main

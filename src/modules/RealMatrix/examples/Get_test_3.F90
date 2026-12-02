!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Get that joins a 2D array of RealMatrix_ blocks

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE BaseType, ONLY: TypeRealMatrix
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: ASSIGNMENT(=)
USE RealMatrix_Method, ONLY: Get
USE RealMatrix_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: 2 x 2 blocks of size 2 x 2 give a 4 x 4 array
BLOCK
  TYPE(RealMatrix_) :: blocks(2, 2)
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: b(2, 2)
  INTEGER(I4B) :: ii, jj
  DO jj = 1, 2
    DO ii = 1, 2
      b = REAL(10 * ii + jj, DFP)
      CALL Initiate(blocks(ii, jj), b)
    END DO
  END DO
  ans = Get(blocks, 1.0_DFP)
  CALL OK(ALL(SHAPE(ans) .EQ. [4, 4]), "Get7: shape")
  CALL OK(ALL(ans(1:2, 1:2) .EQ. 11.0_DFP), "Get7: block (1,1)")
  CALL OK(ALL(ans(3:4, 1:2) .EQ. 21.0_DFP), "Get7: block (2,1)")
  CALL OK(ALL(ans(1:2, 3:4) .EQ. 12.0_DFP), "Get7: block (1,2)")
  CALL OK(ALL(ans(3:4, 3:4) .EQ. 22.0_DFP), "Get7: block (2,2)")
END BLOCK

! Test 2: a column of blocks with different heights
BLOCK
  TYPE(RealMatrix_) :: blocks(2, 1)
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: b1(1, 2), b2(2, 2)
  b1 = 1.0_DFP
  b2 = 2.0_DFP
  CALL Initiate(blocks(1, 1), b1)
  CALL Initiate(blocks(2, 1), b2)
  ans = Get(blocks, 1.0_DFP)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 2]), "Get7: column of blocks shape")
  CALL OK(ALL(ans(1, :) .EQ. 1.0_DFP), "Get7: top block")
  CALL OK(ALL(ans(2:3, :) .EQ. 2.0_DFP), "Get7: bottom block")
END BLOCK

! Test 3: Get with a RealMatrix_ dataType joins blocks the same way
BLOCK
  TYPE(RealMatrix_) :: blocks(1, 2), ans
  REAL(DFP) :: b1(2, 1), b2(2, 3)
  b1 = 1.0_DFP
  b2 = 2.0_DFP
  CALL Initiate(blocks(1, 1), b1)
  CALL Initiate(blocks(1, 2), b2)
  ans = Get(blocks, TypeRealMatrix)
  CALL OK(ALL(SHAPE(ans%val) .EQ. [2, 4]), "Get8: shape")
  CALL OK(ALL(ans%val(:, 1) .EQ. 1.0_DFP), "Get8: left block")
  CALL OK(ALL(ans%val(:, 2:4) .EQ. 2.0_DFP), "Get8: right block")
END BLOCK

END PROGRAM main

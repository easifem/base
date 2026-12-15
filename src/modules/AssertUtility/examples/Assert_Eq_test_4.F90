!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing Assert_Eq with a vector of integers

PROGRAM main
USE AssertUtility, ONLY: Assert_Eq
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: all entries are equal
BLOCK
  INTEGER(I4B) :: ans
  ans = Assert_Eq([4_I4B, 4_I4B, 4_I4B, 4_I4B, 4_I4B], "Assert_Eq_test_4")
  CALL OK(ans .EQ. 4_I4B, "Assert_Eq(nn) positive")
END BLOCK

! Test 2: zero and negative entries
BLOCK
  INTEGER(I4B) :: ans
  ans = Assert_Eq([0_I4B, 0_I4B, 0_I4B], "Assert_Eq_test_4")
  CALL OK(ans .EQ. 0_I4B, "Assert_Eq(nn) zero")

  ans = Assert_Eq([-3_I4B, -3_I4B, -3_I4B], "Assert_Eq_test_4")
  CALL OK(ans .EQ. -3_I4B, "Assert_Eq(nn) negative")
END BLOCK

! Test 3: vector of size one
BLOCK
  INTEGER(I4B) :: ans
  ans = Assert_Eq([9_I4B], "Assert_Eq_test_4")
  CALL OK(ans .EQ. 9_I4B, "Assert_Eq(nn) size one")
END BLOCK

! Test 4: array section with a stride, the skipped entries differ
BLOCK
  INTEGER(I4B) :: ans, nn(5)
  nn = [2, 7, 2, 8, 2]
  ans = Assert_Eq(nn(1:5:2), "Assert_Eq_test_4")
  CALL OK(ans .EQ. 2_I4B, "Assert_Eq(nn) array section")
END BLOCK

! Test 5: keyword arguments, shape of a cube
BLOCK
  REAL(DFP) :: a(3, 3, 3)
  INTEGER(I4B) :: ans
  ans = Assert_Eq(nn=SHAPE(a), string="Assert_Eq_test_4")
  CALL OK(ans .EQ. 3_I4B, "Assert_Eq(nn) shape of a cube")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Reverse an integer rank-3 array along a dimension

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE ReverseUtility, ONLY: Reverse
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: a(3, 3, 3), a0(3, 3, 3), b(3, 3, 3)
INTEGER(INT8) :: c(2, 2, 2), c0(2, 2, 2)
INTEGER(I4B) :: ii

a0 = RESHAPE([(ii, ii=1, 27)], [3, 3, 3])

! Test 1: dim=1, 2 and 3 on the whole array
BLOCK
  a = a0
  CALL Reverse(a, 1_I4B, 3_I4B, 1_I4B, 3_I4B, 1_I4B, 3_I4B, 1_I4B)
  CALL OK(ALL(a .EQ. a0(3:1:-1, :, :)), "dim=1")

  a = a0
  CALL Reverse(a, 1_I4B, 3_I4B, 1_I4B, 3_I4B, 1_I4B, 3_I4B, 2_I4B)
  CALL OK(ALL(a .EQ. a0(:, 3:1:-1, :)), "dim=2")

  a = a0
  CALL Reverse(a, 1_I4B, 3_I4B, 1_I4B, 3_I4B, 1_I4B, 3_I4B, 3_I4B)
  CALL OK(ALL(a .EQ. a0(:, :, 3:1:-1)), "dim=3")
END BLOCK

! Test 2: dim=1 on a block, other entries are untouched
BLOCK
  a = a0
  CALL Reverse(a, 1_I4B, 3_I4B, 2_I4B, 3_I4B, 1_I4B, 2_I4B, 1_I4B)
  b = a0
  b(:, 2:3, 1:2) = a0(3:1:-1, 2:3, 1:2)
  CALL OK(ALL(a .EQ. b), "dim=1 on a(1:3, 2:3, 1:2)")
END BLOCK

! Test 3: an invalid dim changes nothing
BLOCK
  a = a0
  CALL Reverse(a, 1_I4B, 3_I4B, 1_I4B, 3_I4B, 1_I4B, 3_I4B, 4_I4B)
  CALL OK(ALL(a .EQ. a0), "dim=4 changes nothing")
END BLOCK

! Test 4: INT8
BLOCK
  c0 = RESHAPE([(INT(ii, INT8), ii=1, 8)], [2, 2, 2])
  c = c0
  CALL Reverse(c, 1_I4B, 2_I4B, 1_I4B, 2_I4B, 1_I4B, 2_I4B, 3_I4B)
  CALL OK(ALL(c .EQ. c0(:, :, 2:1:-1)), "INT8, dim=3")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing Assert_Eq with three integers

PROGRAM main
USE AssertUtility, ONLY: Assert_Eq
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: equal positive integers
BLOCK
  INTEGER(I4B) :: ans
  ans = Assert_Eq(4_I4B, 4_I4B, 4_I4B, "Assert_Eq_test_2")
  CALL OK(ans .EQ. 4_I4B, "Assert_Eq(n1, n2, n3) positive")
END BLOCK

! Test 2: zero and negative integers
BLOCK
  INTEGER(I4B) :: ans
  ans = Assert_Eq(0_I4B, 0_I4B, 0_I4B, "Assert_Eq_test_2")
  CALL OK(ans .EQ. 0_I4B, "Assert_Eq(n1, n2, n3) zero")

  ans = Assert_Eq(-3_I4B, -3_I4B, -3_I4B, "Assert_Eq_test_2")
  CALL OK(ans .EQ. -3_I4B, "Assert_Eq(n1, n2, n3) negative")
END BLOCK

! Test 3: keyword arguments, common size of three arrays
BLOCK
  REAL(DFP) :: a(5, 5), x(5)
  INTEGER(I4B) :: ans
  ans = Assert_Eq(n1=SIZE(a, 1), n2=SIZE(a, 2), n3=SIZE(x), &
                  string="Assert_Eq_test_2")
  CALL OK(ans .EQ. 5_I4B, "Assert_Eq(n1, n2, n3) size of arrays")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing Assert_Eq with four integers

PROGRAM main
USE AssertUtility, ONLY: Assert_Eq
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: equal positive integers
BLOCK
  INTEGER(I4B) :: ans
  ans = Assert_Eq(4_I4B, 4_I4B, 4_I4B, 4_I4B, "Assert_Eq_test_3")
  CALL OK(ans .EQ. 4_I4B, "Assert_Eq(n1, n2, n3, n4) positive")
END BLOCK

! Test 2: zero and negative integers
BLOCK
  INTEGER(I4B) :: ans
  ans = Assert_Eq(0_I4B, 0_I4B, 0_I4B, 0_I4B, "Assert_Eq_test_3")
  CALL OK(ans .EQ. 0_I4B, "Assert_Eq(n1, n2, n3, n4) zero")

  ans = Assert_Eq(-3_I4B, -3_I4B, -3_I4B, -3_I4B, "Assert_Eq_test_3")
  CALL OK(ans .EQ. -3_I4B, "Assert_Eq(n1, n2, n3, n4) negative")
END BLOCK

! Test 3: keyword arguments, common size of two square matrices
BLOCK
  REAL(DFP) :: a(5, 5), b(5, 5)
  INTEGER(I4B) :: ans
  ans = Assert_Eq(n1=SIZE(a, 1), n2=SIZE(a, 2), n3=SIZE(b, 1), &
                  n4=SIZE(b, 2), string="Assert_Eq_test_3")
  CALL OK(ans .EQ. 5_I4B, "Assert_Eq(n1, n2, n3, n4) size of matrices")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing Assert_Eq with two integers

PROGRAM main
USE AssertUtility, ONLY: Assert_Eq
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: equal positive integers
BLOCK
  INTEGER(I4B) :: ans
  ans = Assert_Eq(4_I4B, 4_I4B, "Assert_Eq_test_1")
  CALL OK(ans .EQ. 4_I4B, "Assert_Eq(n1, n2) positive")
END BLOCK

! Test 2: zero and negative integers
BLOCK
  INTEGER(I4B) :: ans
  ans = Assert_Eq(0_I4B, 0_I4B, "Assert_Eq_test_1")
  CALL OK(ans .EQ. 0_I4B, "Assert_Eq(n1, n2) zero")

  ans = Assert_Eq(-3_I4B, -3_I4B, "Assert_Eq_test_1")
  CALL OK(ans .EQ. -3_I4B, "Assert_Eq(n1, n2) negative")
END BLOCK

! Test 3: largest integer
BLOCK
  INTEGER(I4B) :: ans, big
  big = HUGE(big)
  ans = Assert_Eq(big, big, "Assert_Eq_test_1")
  CALL OK(ans .EQ. big, "Assert_Eq(n1, n2) largest integer")
END BLOCK

! Test 4: keyword arguments, common size of two arrays
BLOCK
  REAL(DFP) :: a(3, 5), b(5, 2)
  INTEGER(I4B) :: ans
  ans = Assert_Eq(n1=SIZE(a, 2), n2=SIZE(b, 1), &
                  string="Assert_Eq_test_1")
  CALL OK(ans .EQ. 5_I4B, "Assert_Eq(n1, n2) size of two arrays")
END BLOCK

! Test 5: the arguments are not changed
BLOCK
  INTEGER(I4B) :: ans, n1, n2
  n1 = 7
  n2 = 7
  ans = Assert_Eq(n1, n2, "Assert_Eq_test_1")
  CALL OK(ans .EQ. 7_I4B .AND. n1 .EQ. 7_I4B .AND. n2 .EQ. 7_I4B, &
          "Assert_Eq(n1, n2) keeps the arguments")
END BLOCK

END PROGRAM main

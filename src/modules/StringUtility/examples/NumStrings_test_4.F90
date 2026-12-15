!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing NumStrings for a repeat count before a quoted substring

PROGRAM main
USE GlobalData, ONLY: I4B
USE StringUtility, ONLY: NumStrings
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the repeat count is at the start of the string
CALL OK(NumStrings("2*'x'") .EQ. 2_I4B, "2*'x'")
CALL OK(NumStrings("2*'x' b") .EQ. 3_I4B, "2*'x' b")
CALL OK(NumStrings('2*"x" b') .EQ. 3_I4B, '2*"x" b')

! Test 2: the repeat count is after another word
CALL OK(NumStrings("a 1*'x'") .EQ. 2_I4B, "a 1*'x'")
CALL OK(NumStrings("a 3*'x' b") .EQ. 5_I4B, "a 3*'x' b")

! Test 3: the quoted substring has a blank
CALL OK(NumStrings("a 2*'x y' b") .EQ. 4_I4B, "a 2*'x y' b")

! Test 4: two repeated quoted substrings
CALL OK(NumStrings("2*'x' 3*'y'") .EQ. 5_I4B, "2*'x' 3*'y'")

! Test 5: not a valid repeat count, the word counts once
CALL OK(NumStrings("a 0*'x' b") .EQ. 3_I4B, "a 0*'x' b")

END PROGRAM main

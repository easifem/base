!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing NumStrings for text before * that is not a repeat count

PROGRAM main
USE GlobalData, ONLY: I4B
USE StringUtility, ONLY: NumStrings
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the text before * is not an integer
! The slash and the star are separate strings, because the preprocessor
! can read them together as the start of a C comment.
CALL OK(NumStrings("a /"//"* b") .EQ. 3_I4B, "a word of slash and star")
CALL OK(NumStrings("/"//"* b") .EQ. 2_I4B, "starts with slash and star")
CALL OK(NumStrings("a ,* b") .EQ. 3_I4B, "a ,* b")
CALL OK(NumStrings("a * b") .EQ. 3_I4B, "a * b")
CALL OK(NumStrings("a 2,3*b") .EQ. 2_I4B, "a 2,3*b")
CALL OK(NumStrings("a 2/"//"*b") .EQ. 2_I4B, "a number and a slash")

! Test 2: the integer before * is not positive
CALL OK(NumStrings("a 0*b") .EQ. 2_I4B, "a 0*b")
CALL OK(NumStrings("0*a b") .EQ. 2_I4B, "0*a b")
CALL OK(NumStrings("a -3*b") .EQ. 2_I4B, "a -3*b")
CALL OK(NumStrings("-3*a b") .EQ. 2_I4B, "-3*a b")

! Test 3: a valid repeat count
CALL OK(NumStrings("a 1*b") .EQ. 2_I4B, "a 1*b")
CALL OK(NumStrings("a 12*b") .EQ. 13_I4B, "a 12*b")

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing NumStrings for doubled and mixed quotes

PROGRAM main
USE GlobalData, ONLY: I4B
USE StringUtility, ONLY: NumStrings
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the other kind of quote inside a quoted substring is text
! The string is "a'b" "c'd"
CALL OK(NumStrings('"a''b" "c''d"') .EQ. 2_I4B, "two mixed substrings")
! The string is "it's" x
CALL OK(NumStrings('"it''s" x') .EQ. 2_I4B, "one ' inside double quotes")
! The string is 'a "b' c
CALL OK(NumStrings("'a ""b' c") .EQ. 2_I4B, 'one " inside single quotes')

! Test 2: a doubled quote is text
! The string is 'it''s' c
CALL OK(NumStrings("'it''''s' c") .EQ. 2_I4B, "doubled single quote")
! The string is "a "" b" c
CALL OK(NumStrings('"a "" b" c') .EQ. 2_I4B, "doubled double quote")
! The string is '' c
CALL OK(NumStrings("'''' c") .EQ. 2_I4B, "empty quoted substring")

! Test 3: a repeat count before a substring with quotes
! The string is 2*'it''s' c
CALL OK(NumStrings("2*'it''''s' c") .EQ. 3_I4B, "repeat count")

! Test 4: a star inside a quoted substring is text
CALL OK(NumStrings("'2*a' b") .EQ. 2_I4B, "star inside quotes")

! Test 5: the kind of the open quote gives the error
! The string is "it's x
CALL OK(NumStrings('"it''s x') .EQ. -2_I4B, "open double quote")
! The string is 'a "b" c
CALL OK(NumStrings("'a ""b"" c") .EQ. -1_I4B, "open single quote")

END PROGRAM main

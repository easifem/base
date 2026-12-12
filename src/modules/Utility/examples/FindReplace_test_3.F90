!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: FindReplace does not search the trailing blanks of the string

PROGRAM main
USE GlobalData, ONLY: LGT
USE StringUtility, ONLY: FindReplace
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(LEN=10) :: astr
LOGICAL(LGT) :: isok

! Test 1: only the blank in the text is replaced
astr = "a b"
CALL FindReplace(astr, " ", "_")
CALL OK(astr .EQ. "a_b", "blank to underscore")

! Test 2: a longer replacement fits
astr = "a b"
CALL FindReplace(astr, " ", "--", isok)
CALL OK(isok, "longer replacement: isok is true")
CALL OK(astr .EQ. "a--b", "longer replacement of a blank")

! Test 3: a pattern that ends with a blank
astr = "ab ab"
CALL FindReplace(astr, "b ", "c")
CALL OK(astr .EQ. "acab", "no match at the end of the text")

! Test 4: blanks at the start of the string are text
astr = "  ab"
CALL FindReplace(astr, " ", "_")
CALL OK(astr .EQ. "__ab", "leading blanks")

! Test 5: a blank string has nothing to replace
astr = ""
CALL FindReplace(astr, " ", "_", isok)
CALL OK(isok .AND. astr .EQ. "", "blank string")

END PROGRAM main

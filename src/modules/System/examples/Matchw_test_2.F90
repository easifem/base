!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Matchw at the end of the string

PROGRAM main
USE System_Utility, ONLY: Matchw
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the last character is repeated
CALL OK(Matchw("abb", "*b"), "Matchw: *b matches abb")
CALL OK(Matchw("class", "*s"), "Matchw: *s matches class")

! Test 2: the string ends while ? still needs a character
CALL OK(.NOT. Matchw("aba", "*a?c"), "Matchw: *a?c does not match aba")

! Test 3: an empty string
CALL OK(Matchw("", ""), "Matchw: two empty strings")
CALL OK(.NOT. Matchw("", "?"), "Matchw: ? does not match nothing")
CALL OK(.NOT. Matchw("", "*a"), "Matchw: *a does not match nothing")
END PROGRAM main

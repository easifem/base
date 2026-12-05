!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Matchw retries after a * near the end of the string

PROGRAM main
USE System_Utility, ONLY: Matchw
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the * must take more characters after a partial match
CALL OK(Matchw("abab", "*ab"), "Matchw: *ab matches abab")
CALL OK(Matchw("aaa", "*a"), "Matchw: *a matches aaa")
CALL OK(Matchw("glass", "*ss"), "Matchw: *ss matches glass")
CALL OK(.NOT. Matchw("abac", "*ab"), "Matchw: *ab does not match abac")

! Test 2: ? after a * at the end of the string
CALL OK(Matchw("xyz", "*?"), "Matchw: *? matches xyz")
CALL OK(Matchw("ab", "*?*?*"), "Matchw: *?*?* matches ab")
CALL OK(.NOT. Matchw("a", "*??"), "Matchw: *?? does not match a")

! Test 3: one character
CALL OK(Matchw("a", "a"), "Matchw: a matches a")
CALL OK(.NOT. Matchw("a", ""), "Matchw: empty pattern does not match a")
CALL OK(Matchw("a", "**"), "Matchw: ** matches a")
END PROGRAM main

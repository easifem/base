!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Matchw

PROGRAM main
USE System_Utility, ONLY: Matchw
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: strings without wildcards
CALL OK(Matchw("abc", "abc"), "Matchw: equal strings")
CALL OK(.NOT. Matchw("abc", "abd"), "Matchw: other strings")
CALL OK(.NOT. Matchw("abc", "ab"), "Matchw: short pattern")
CALL OK(.NOT. Matchw("ab", "abc"), "Matchw: long pattern")

! Test 2: ? matches exactly one character
CALL OK(Matchw("abc", "a?c"), "Matchw: ? in the middle")
CALL OK(Matchw("abc", "???"), "Matchw: only ?")
CALL OK(.NOT. Matchw("ab", "ab?"), "Matchw: ? needs a character")

! Test 3: * matches any number of characters
CALL OK(Matchw("abc", "*"), "Matchw: only *")
CALL OK(Matchw("", "*"), "Matchw: * matches nothing")
CALL OK(Matchw("abc", "a*"), "Matchw: * at the end")
CALL OK(Matchw("abc", "*c"), "Matchw: * at the start")
CALL OK(Matchw("abc", "a*c"), "Matchw: * in the middle")
CALL OK(Matchw("abc", "abc*"), "Matchw: * matches no character")
CALL OK(Matchw("abc", "a**c"), "Matchw: two *")
CALL OK(.NOT. Matchw("abc", "*d"), "Matchw: no match with *")

! Test 4: the first candidate after * does not match
CALL OK(Matchw("mississippi", "*sip*"), "Matchw: *sip*")
CALL OK(Matchw("abcb", "*b"), "Matchw: *b")
CALL OK(Matchw("ababac", "*abac"), "Matchw: *abac")
CALL OK(Matchw("aaab", "*aab"), "Matchw: *aab")

! Test 5: file names
CALL OK(Matchw("main.F90", "*.F90"), "Matchw: *.F90")
CALL OK(Matchw("test_1.F90", "test_?.*"), "Matchw: test_?.*")
CALL OK(.NOT. Matchw("main.F90", "*.txt"), "Matchw: *.txt")
END PROGRAM main

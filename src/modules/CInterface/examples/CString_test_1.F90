!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing CString

PROGRAM main
USE CInterface, ONLY: CString
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(:, KIND=C_CHAR), ALLOCATABLE :: ans

! Test 1: a NUL character is appended
ans = CString("abc")
CALL OK(LEN(ans) .EQ. 4, "CString: length")
CALL OK(ans(1:3) .EQ. "abc", "CString: text")
CALL OK(ans(4:4) .EQ. C_NULL_CHAR, "CString: NUL")

! Test 2: trailing blanks are removed, leading blanks are kept
ans = CString(" ab   ")
CALL OK(LEN(ans) .EQ. 4, "CString: blanks, length")
CALL OK(ans .EQ. " ab"//C_NULL_CHAR, "CString: blanks, text")

! Test 3: an empty string gives only the NUL character
ans = CString("")
CALL OK(LEN(ans) .EQ. 1, "CString: empty string, length")
CALL OK(ans(1:1) .EQ. C_NULL_CHAR, "CString: empty string, NUL")

END PROGRAM main

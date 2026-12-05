!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Testing FString with a scalar character string
!
! FString also takes a scalar string, such as the result of CString.
! So FString(CString(x)) gives TRIM(x).

PROGRAM main
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_NULL_CHAR
USE CInterface, ONLY: CString
USE CInterface, ONLY: FString
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: round trip through CString
CALL OK(FString(CString("abc")) .EQ. "abc", "FString: CString round trip")
CALL OK(LEN(FString(CString("abc  "))) .EQ. 3, &
        "FString: CString trims trailing blanks")

! Test 2: the text ends at the first NUL
CALL OK(FString("ab"//C_NULL_CHAR//"x") .EQ. "ab", "FString: stops at NUL")
CALL OK(LEN(FString("ab"//C_NULL_CHAR//"x")) .EQ. 2, &
        "FString: length before NUL")

! Test 3: without NUL the whole string is used
CALL OK(LEN(FString("a b ")) .EQ. 4, "FString: no NUL, blanks kept")

! Test 4: empty strings
CALL OK(LEN(FString(C_NULL_CHAR)) .EQ. 0, "FString: only NUL")
CALL OK(LEN(FString("")) .EQ. 0, "FString: empty string")

END PROGRAM main

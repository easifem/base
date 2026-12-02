!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing FString

PROGRAM main
USE CInterface, ONLY: FString
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1, KIND=C_CHAR) :: buf(5)

! Test 1: the text ends at the NUL character
buf = ["a", "b", "c", C_NULL_CHAR, "x"]
CALL OK(FString(buf) .EQ. "abc", "FString: abc")
CALL OK(LEN(FString(buf)) .EQ. 3, "FString: length")

! Test 2: without a NUL character the whole vector is used
buf = ["a", "b", "c", "d", "e"]
CALL OK(FString(buf) .EQ. "abcde", "FString: no NUL")
CALL OK(LEN(FString(buf)) .EQ. 5, "FString: no NUL, length")

! Test 3: trailing blanks are kept
buf = ["a", " ", " ", C_NULL_CHAR, "x"]
CALL OK(LEN(FString(buf)) .EQ. 3, "FString: blanks are kept")

! Test 4: empty string
buf(1) = C_NULL_CHAR
CALL OK(LEN(FString(buf)) .EQ. 0, "FString: empty string")

END PROGRAM main

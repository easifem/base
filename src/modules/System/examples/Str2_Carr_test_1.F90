!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Str2_Carr

PROGRAM main
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_NULL_CHAR
USE System_Utility, ONLY: Str2_Carr
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(len=1, kind=C_CHAR) :: arr4(4), arr6(6), arr1(1)

! Test 1: the array ends with the null character
arr4 = Str2_Carr("abc")
CALL OK(ALL(arr4 .EQ. ["a", "b", "c", C_NULL_CHAR]), "Str2_Carr: array")
CALL OK(SIZE(Str2_Carr("abc")) .EQ. 4, "Str2_Carr: size")

! Test 2: trailing spaces are kept; the null character is last
arr6 = Str2_Carr("abc  ")
CALL OK(ALL(arr6 .EQ. ["a", "b", "c", " ", " ", C_NULL_CHAR]), &
        "Str2_Carr: trailing spaces")

! Test 3: an empty string
arr1 = Str2_Carr("")
CALL OK(arr1(1) .EQ. C_NULL_CHAR, "Str2_Carr: empty string")
END PROGRAM main

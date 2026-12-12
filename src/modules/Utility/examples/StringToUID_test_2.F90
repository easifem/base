!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: StringToUID of strings with characters below 'A', not negative

PROGRAM main
USE GlobalData, ONLY: I4B
USE HashingUtility, ONLY: StringToUID
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Digits, '*', '-', ... have positive weights, like all characters. The
! expected values are those of the polynomial hash with p = 257 and
! m = 1000009.
CALL OK(StringToUID("x-2") .EQ. 380415_I4B, "x-2 = 380415")
CALL OK(StringToUID("x-12") .EQ. 10815_I4B, "x-12 = 10815")
CALL OK(StringToUID("x**2") .EQ. 547710_I4B, "x**2 = 547710")
CALL OK(StringToUID("x**12") .EQ. 561365_I4B, "x**12 = 561365")

CALL OK(StringToUID("x**2") .GE. 0_I4B, "x**2 is not negative")
CALL OK(StringToUID("x**2") .NE. StringToUID("x**12"), "x**2 /= x**12")
CALL OK(StringToUID("x-2") .NE. StringToUID("x**2"), "x-2 /= x**2")

END PROGRAM main

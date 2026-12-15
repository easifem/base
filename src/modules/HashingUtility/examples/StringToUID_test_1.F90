!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: StringToUID of letters, the value depends on the letter and order

PROGRAM main
USE GlobalData, ONLY: I4B
USE HashingUtility, ONLY: StringToUID
USE Test_Method, ONLY: OK
IMPLICIT NONE

! The weight of a character c is ICHAR(c) + 1, so that
! A = 66, B = 67, ..., Z = 91, a = 98, ..., z = 123.
CALL OK(StringToUID("A") .EQ. 66_I4B, "A = 66")
CALL OK(StringToUID("B") .EQ. 67_I4B, "B = 67")
CALL OK(StringToUID("Z") .EQ. 91_I4B, "Z = 91")
CALL OK(StringToUID("a") .EQ. 98_I4B, "a = 98")
CALL OK(StringToUID("z") .EQ. 123_I4B, "z = 123")

! The base of the polynomial is p = 257
! AB = 66 + 67 * 257, BA = 67 + 66 * 257,
! AAA = MOD(66 * (1 + 257 + 257**2), 1000009)
CALL OK(StringToUID("AB") .EQ. 17285_I4B, "AB = 17285")
CALL OK(StringToUID("BA") .EQ. 17029_I4B, "BA = 17029")
CALL OK(StringToUID("AAA") .EQ. 376226_I4B, "AAA = 376226")

CALL OK(StringToUID("AB") .NE. StringToUID("BA"), "order matters")
CALL OK(StringToUID("A") .NE. StringToUID("a"), "case matters")

END PROGRAM main

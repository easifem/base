!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: C_F_String with a C string without NUL
!
! The character array has no NUL. The copy stops at the end of the
! array or when the Fortran string is full, and reads nothing past
! the array. Build in Debug with bounds checks to see a read past it.

PROGRAM main
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_LOC
USE CInterface, ONLY: C_F_String
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: array and string have the same length
BLOCK
  CHARACTER(1, KIND=C_CHAR) :: buf(3)
  CHARACTER(3) :: astr
  buf = ["a", "b", "c"]
  astr = "xxx"
  CALL C_F_String(astr, buf)
  CALL OK(astr .EQ. "abc", "C_F_String: chars, no NUL, same length")
END BLOCK

! Test 2: array shorter than the string, the rest is blank
BLOCK
  CHARACTER(1, KIND=C_CHAR) :: buf(2)
  CHARACTER(4) :: astr
  buf = ["a", "b"]
  astr = "xxxx"
  CALL C_F_String(astr, buf)
  CALL OK(astr .EQ. "ab  ", "C_F_String: chars, no NUL, short array")
END BLOCK

! Test 3: pointer to an array without NUL that fills the string
BLOCK
  CHARACTER(1, KIND=C_CHAR), TARGET :: buf(3)
  CHARACTER(3) :: astr
  buf = ["a", "b", "c"]
  astr = "xxx"
  CALL C_F_String(astr, C_LOC(buf))
  CALL OK(astr .EQ. "abc", "C_F_String: pointer, no NUL, string full")
END BLOCK

END PROGRAM main

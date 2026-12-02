!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_F_String for a C pointer and for a character vector
!
! The order of the arguments depends on the type of the C string:
! C_F_String(F_string, cptr) and C_F_String(chars, F_string).

PROGRAM main
USE CInterface, ONLY: C_F_String
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE ISO_C_BINDING, ONLY: C_NULL_PTR
USE ISO_C_BINDING, ONLY: C_PTR
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1, KIND=C_CHAR), TARGET :: buf(10)
TYPE(C_PTR) :: cptr

buf = C_NULL_CHAR
buf(1:5) = ["a", "b", "c", "d", "e"]
cptr = C_LOC(buf)

! Test 1: the Fortran string is longer, the rest is blank
BLOCK
  CHARACTER(8) :: astr
  astr = "xxxxxxxx"
  CALL C_F_String(astr, cptr)
  CALL OK(astr .EQ. "abcde   ", "C_F_String: pointer, padded")

  astr = "xxxxxxxx"
  CALL C_F_String(buf, astr)
  CALL OK(astr .EQ. "abcde   ", "C_F_String: chars, padded")
END BLOCK

! Test 2: the Fortran string is shorter, the text is truncated
BLOCK
  CHARACTER(3) :: astr
  CALL C_F_String(astr, cptr)
  CALL OK(astr .EQ. "abc", "C_F_String: pointer, truncated")

  CALL C_F_String(buf, astr)
  CALL OK(astr .EQ. "abc", "C_F_String: chars, truncated")
END BLOCK

! Test 3: same length
BLOCK
  CHARACTER(5) :: astr
  CALL C_F_String(astr, cptr)
  CALL OK(astr .EQ. "abcde", "C_F_String: pointer, same length")

  CALL C_F_String(buf, astr)
  CALL OK(astr .EQ. "abcde", "C_F_String: chars, same length")
END BLOCK

! Test 4: a null pointer gives a blank string
BLOCK
  CHARACTER(4) :: astr
  astr = "xxxx"
  CALL C_F_String(astr, C_NULL_PTR)
  CALL OK(astr .EQ. "    ", "C_F_String: null pointer")
END BLOCK

! Test 5: an empty C string gives a blank string
BLOCK
  CHARACTER(4) :: astr
  buf(1) = C_NULL_CHAR
  astr = "xxxx"
  CALL C_F_String(astr, cptr)
  CALL OK(astr .EQ. "    ", "C_F_String: pointer, empty")

  astr = "xxxx"
  CALL C_F_String(buf, astr)
  CALL OK(astr .EQ. "    ", "C_F_String: chars, empty")
END BLOCK

END PROGRAM main

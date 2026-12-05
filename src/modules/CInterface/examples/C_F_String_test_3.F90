!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: C_F_String at the end of the Fortran string
!
! The C string is one shorter than the Fortran string, or exactly as
! long. The last place must be blank in the first case and hold the
! last character in the second case.

PROGRAM main
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_LOC
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_NULL_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_PTR
USE CInterface, ONLY: ASSIGNMENT(=)
USE CInterface, ONLY: C_F_String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1, KIND=C_CHAR), TARGET :: buf(6)
TYPE(C_PTR) :: cptr

buf = C_NULL_CHAR
buf(1:4) = ["w", "x", "y", "z"]
cptr = C_LOC(buf)

! Test 1: assignment, text one shorter than the string
BLOCK
  CHARACTER(5) :: astr
  astr = "-----"
  astr = cptr
  CALL OK(astr .EQ. "wxyz ", "Assignment: last place is blank")
END BLOCK

! Test 2: text exactly as long as the string
BLOCK
  CHARACTER(4) :: astr
  astr = "----"
  CALL C_F_String(astr, cptr)
  CALL OK(astr .EQ. "wxyz", "C_F_String: pointer, string full")

  astr = "----"
  CALL C_F_String(buf, astr)
  CALL OK(astr .EQ. "wxyz", "C_F_String: chars, string full")
END BLOCK

END PROGRAM main

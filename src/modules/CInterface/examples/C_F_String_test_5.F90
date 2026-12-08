!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: C_F_String and C2Fortran take the output first in both forms
!
! The Fortran string comes first for a C pointer and for a character
! array. Keyword arguments F_string and C_string work for both forms.

PROGRAM main
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_LOC
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_NULL_CHAR
USE CInterface, ONLY: C2Fortran
USE CInterface, ONLY: C_F_String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1, KIND=C_CHAR), TARGET :: buf(4)
CHARACTER(5) :: astr

buf = ["a", "b", "c", C_NULL_CHAR]

! Test 1: C_F_String, same order for pointer and array
BLOCK
  astr = "xxxxx"
  CALL C_F_String(astr, C_LOC(buf))
  CALL OK(astr .EQ. "abc  ", "C_F_String: pointer, output first")

  astr = "xxxxx"
  CALL C_F_String(astr, buf)
  CALL OK(astr .EQ. "abc  ", "C_F_String: array, output first")
END BLOCK

! Test 2: C2Fortran, same order for pointer and array
BLOCK
  astr = "xxxxx"
  CALL C2Fortran(astr, C_LOC(buf))
  CALL OK(astr .EQ. "abc  ", "C2Fortran: pointer, output first")

  astr = "xxxxx"
  CALL C2Fortran(astr, buf)
  CALL OK(astr .EQ. "abc  ", "C2Fortran: array, output first")
END BLOCK

! Test 3: keyword arguments for the array form
BLOCK
  astr = "xxxxx"
  CALL C_F_String(C_string=buf, F_string=astr)
  CALL OK(astr .EQ. "abc  ", "C_F_String: array, keywords")
END BLOCK

END PROGRAM main

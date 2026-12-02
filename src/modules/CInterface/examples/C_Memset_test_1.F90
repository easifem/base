!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_Memset for integers and characters

PROGRAM main
USE CInterface, ONLY: C_Memset
USE GlobalData, ONLY: I4B
USE ISO_C_BINDING, ONLY: C_ASSOCIATED
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_PTR
USE ISO_C_BINDING, ONLY: C_SIZEOF
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(C_PTR) :: ans

! Test 1: set all bytes of an integer vector to zero
BLOCK
  INTEGER(I4B), TARGET :: vec(3)
  INTEGER(C_SIZE_T) :: n
  vec = 5_I4B
  n = 3_C_SIZE_T * C_SIZEOF(vec(1))
  ans = C_Memset(C_LOC(vec), 0_C_INT, n)
  CALL OK(ALL(vec .EQ. 0_I4B), "C_Memset: zero integers")
  CALL OK(C_ASSOCIATED(ans, C_LOC(vec)), "C_Memset: returns s")
END BLOCK

! Test 2: fill a part of a character vector
BLOCK
  CHARACTER(1, KIND=C_CHAR), TARGET :: buf(4)
  buf = "a"
  ans = C_Memset(C_LOC(buf), INT(ICHAR("z"), C_INT), 2_C_SIZE_T)
  CALL OK(ALL(buf .EQ. ["z", "z", "a", "a"]), "C_Memset: two characters")
END BLOCK

END PROGRAM main

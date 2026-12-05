!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C2Fortran for integers, reals and strings
!
! The routine does not release the memory of the C pointer, so the
! memory from C_Malloc is freed here with C_Free.

PROGRAM main
USE CInterface, ONLY: C2Fortran
USE CInterface, ONLY: C_Free
USE CInterface, ONLY: C_Malloc
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_F_POINTER
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE ISO_C_BINDING, ONLY: C_PTR
USE ISO_C_BINDING, ONLY: C_SIZEOF
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(C_PTR) :: cptr

! Test 1: vector of integers
BLOCK
  INTEGER(I4B), POINTER :: p(:)
  INTEGER(I4B) :: vec(2)
  cptr = C_Malloc(2_C_SIZE_T * C_SIZEOF(vec(1)))
  CALL C_F_POINTER(cptr, p, [2])
  p = [3_I4B, 4_I4B]
  CALL C2Fortran(vec, cptr)
  CALL OK(ALL(vec .EQ. [3_I4B, 4_I4B]), "C2Fortran: integers")
  CALL C_Free(cptr)
END BLOCK

! Test 2: vector of reals
BLOCK
  REAL(DFP), POINTER :: p(:)
  REAL(DFP) :: vec(2)
  cptr = C_Malloc(2_C_SIZE_T * C_SIZEOF(vec(1)))
  CALL C_F_POINTER(cptr, p, [2])
  p = [0.5_DFP, -0.25_DFP]
  CALL C2Fortran(vec, cptr)
  CALL OK(ALL(vec .EQ. [0.5_DFP, -0.25_DFP]), "C2Fortran: reals")
  CALL C_Free(cptr)
END BLOCK

! Test 3: strings, as a C pointer and as a character vector
BLOCK
  CHARACTER(1, KIND=C_CHAR), TARGET :: buf(4)
  CHARACTER(6) :: astr
  buf = ["a", "b", "c", C_NULL_CHAR]
  CALL C2Fortran(astr, C_LOC(buf))
  CALL OK(astr .EQ. "abc   ", "C2Fortran: string from pointer")

  astr = "xxxxxx"
  CALL C2Fortran(buf, astr)
  CALL OK(astr .EQ. "abc   ", "C2Fortran: string from chars")
END BLOCK

END PROGRAM main

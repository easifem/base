!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_Associated_Pure

PROGRAM main
USE CInterface, ONLY: C_Associated_Pure
USE GlobalData, ONLY: I4B
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_NULL_PTR
USE ISO_C_BINDING, ONLY: C_PTR
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), TARGET :: anInt
TYPE(C_PTR) :: cptr

anInt = 1_I4B

! Test 1: null pointer
cptr = C_NULL_PTR
CALL OK(.NOT. C_Associated_Pure(cptr), "C_Associated_Pure: null")

! Test 2: pointer to a variable
cptr = C_LOC(anInt)
CALL OK(C_Associated_Pure(cptr), "C_Associated_Pure: associated")

END PROGRAM main

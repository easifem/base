!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_Malloc with C_Free

PROGRAM main
USE CInterface, ONLY: C_Free
USE CInterface, ONLY: C_Malloc
USE GlobalData, ONLY: DFP
USE ISO_C_BINDING, ONLY: C_ASSOCIATED
USE ISO_C_BINDING, ONLY: C_F_POINTER
USE ISO_C_BINDING, ONLY: C_PTR
USE ISO_C_BINDING, ONLY: C_SIZEOF
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(C_PTR) :: cptr
REAL(DFP), POINTER :: vec(:)
REAL(DFP) :: aReal

! Test 1: the size is given in bytes
cptr = C_Malloc(3_C_SIZE_T * C_SIZEOF(aReal))
CALL OK(C_ASSOCIATED(cptr), "C_Malloc: allocated")

! Test 2: the memory can be written and read
CALL C_F_POINTER(cptr, vec, [3])
vec = [1.0_DFP, 2.0_DFP, 3.0_DFP]
CALL OK(ALL(vec .EQ. [1.0_DFP, 2.0_DFP, 3.0_DFP]), &
        "C_Malloc: write and read")

CALL C_Free(cptr)
END PROGRAM main

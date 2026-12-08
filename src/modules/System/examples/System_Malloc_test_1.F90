!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Malloc

PROGRAM main
USE GlobalData, ONLY: DFP
USE ISO_C_BINDING, ONLY: C_F_POINTER
USE ISO_C_BINDING, ONLY: C_INTPTR_T
USE ISO_C_BINDING, ONLY: C_NULL_PTR
USE ISO_C_BINDING, ONLY: C_SIZEOF
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE SystemInterface, ONLY: System_Free
USE SystemInterface, ONLY: System_Malloc
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_INTPTR_T) :: addr
REAL(DFP), POINTER :: vec(:)
REAL(DFP) :: aReal

! Test 1: the size is given in bytes
addr = System_Malloc(3_C_SIZE_T * C_SIZEOF(aReal))
CALL OK(addr .NE. 0, "System_Malloc: address is not zero")

! Test 2: the memory can be written and read
CALL C_F_POINTER(TRANSFER(addr, C_NULL_PTR), vec, [3])
vec = [1.0_DFP, 2.0_DFP, 3.0_DFP]
CALL OK(ALL(vec .EQ. [1.0_DFP, 2.0_DFP, 3.0_DFP]), &
        "System_Malloc: write and read")

CALL System_Free(addr)
END PROGRAM main

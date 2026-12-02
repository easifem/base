!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Realloc

PROGRAM main
USE GlobalData, ONLY: DFP
USE ISO_C_BINDING, ONLY: C_F_POINTER
USE ISO_C_BINDING, ONLY: C_INTPTR_T
USE ISO_C_BINDING, ONLY: C_NULL_PTR
USE ISO_C_BINDING, ONLY: C_SIZEOF
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE SystemInterface, ONLY: System_Free
USE SystemInterface, ONLY: System_Malloc
USE SystemInterface, ONLY: System_Realloc
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_INTPTR_T) :: addr
REAL(DFP), POINTER :: vec(:)
REAL(DFP) :: aReal

addr = System_Malloc(2_C_SIZE_T * C_SIZEOF(aReal))
CALL C_F_POINTER(TRANSFER(addr, C_NULL_PTR), vec, [2])
vec = [1.0_DFP, 2.0_DFP]

! Test 1: the old values are kept when the memory grows
addr = System_Realloc(addr, 1000_C_SIZE_T * C_SIZEOF(aReal))
CALL OK(addr .NE. 0, "System_Realloc: address is not zero")
CALL C_F_POINTER(TRANSFER(addr, C_NULL_PTR), vec, [1000])
CALL OK(ALL(vec(1:2) .EQ. [1.0_DFP, 2.0_DFP]), &
        "System_Realloc: keeps the old values")

! Test 2: the new memory can be written and read
vec(1000) = 5.0_DFP
CALL OK(vec(1000) .EQ. 5.0_DFP, "System_Realloc: write and read")
CALL System_Free(addr)

! Test 3: a zero address allocates new memory
addr = System_Realloc(0_C_INTPTR_T, 16_C_SIZE_T)
CALL OK(addr .NE. 0, "System_Realloc: zero address")
CALL System_Free(addr)
END PROGRAM main

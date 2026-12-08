!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Calloc

PROGRAM main
USE ISO_C_BINDING, ONLY: C_F_POINTER
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_INTPTR_T
USE ISO_C_BINDING, ONLY: C_NULL_PTR
USE ISO_C_BINDING, ONLY: C_SIZEOF
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE SystemInterface, ONLY: System_Calloc
USE SystemInterface, ONLY: System_Free
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_INTPTR_T) :: addr
INTEGER(C_INT), POINTER :: vec(:)

! Test 1: the memory of 5 integers is allocated
addr = System_Calloc(5_C_SIZE_T, C_SIZEOF(1_C_INT))
CALL OK(addr .NE. 0, "System_Calloc: address is not zero")

! Test 2: the memory is set to zero
CALL C_F_POINTER(TRANSFER(addr, C_NULL_PTR), vec, [5])
CALL OK(ALL(vec .EQ. 0), "System_Calloc: memory is zero")

! Test 3: the memory can be written and read
vec = [1, 2, 3, 4, 5]
CALL OK(ALL(vec .EQ. [1, 2, 3, 4, 5]), "System_Calloc: write and read")

CALL System_Free(addr)
END PROGRAM main

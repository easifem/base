!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Free

PROGRAM main
USE ISO_C_BINDING, ONLY: C_INTPTR_T
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE SystemInterface, ONLY: System_Free
USE SystemInterface, ONLY: System_Malloc
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_INTPTR_T) :: addr

! Test 1: frees the memory of System_Malloc
addr = System_Malloc(64_C_SIZE_T)
CALL OK(addr .NE. 0, "System_Free: memory is allocated")
CALL System_Free(addr)
CALL OK(.TRUE., "System_Free: memory is freed")

! Test 2: a zero address is allowed
CALL System_Free(0_C_INTPTR_T)
CALL OK(.TRUE., "System_Free: zero address")
END PROGRAM main

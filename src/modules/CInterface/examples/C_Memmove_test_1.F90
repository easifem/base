!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_Memmove for overlapping ranges

PROGRAM main
USE CInterface, ONLY: C_Memmove
USE GlobalData, ONLY: I4B
USE ISO_C_BINDING, ONLY: C_ASSOCIATED
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_PTR
USE ISO_C_BINDING, ONLY: C_SIZEOF
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), TARGET :: vec(5)
INTEGER(C_SIZE_T) :: n
TYPE(C_PTR) :: ans

n = 4_C_SIZE_T * C_SIZEOF(vec(1))

! Test 1: move to the right, the ranges overlap
vec = [1_I4B, 2_I4B, 3_I4B, 4_I4B, 5_I4B]
ans = C_Memmove(C_LOC(vec(2)), C_LOC(vec(1)), n)
CALL OK(ALL(vec .EQ. [1_I4B, 1_I4B, 2_I4B, 3_I4B, 4_I4B]), &
        "C_Memmove: to the right")
CALL OK(C_ASSOCIATED(ans, C_LOC(vec(2))), "C_Memmove: returns dest")

! Test 2: move to the left, the ranges overlap
vec = [1_I4B, 2_I4B, 3_I4B, 4_I4B, 5_I4B]
ans = C_Memmove(C_LOC(vec(1)), C_LOC(vec(2)), n)
CALL OK(ALL(vec .EQ. [2_I4B, 3_I4B, 4_I4B, 5_I4B, 5_I4B]), &
        "C_Memmove: to the left")

! Test 3: n = 0 changes nothing
vec = 7_I4B
ans = C_Memmove(C_LOC(vec(2)), C_LOC(vec(1)), 0_C_SIZE_T)
CALL OK(ALL(vec .EQ. 7_I4B), "C_Memmove: n = 0")

END PROGRAM main

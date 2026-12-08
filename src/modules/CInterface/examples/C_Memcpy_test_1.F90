!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_Memcpy for a vector of integers

PROGRAM main
USE CInterface, ONLY: C_Memcpy
USE GlobalData, ONLY: I4B
USE ISO_C_BINDING, ONLY: C_ASSOCIATED
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_PTR
USE ISO_C_BINDING, ONLY: C_SIZEOF
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), TARGET :: src(4), dest(4)
INTEGER(C_SIZE_T) :: n
TYPE(C_PTR) :: ans

src = [1_I4B, -2_I4B, 3_I4B, 4_I4B]

! Test 1: copy all bytes
dest = 0_I4B
n = 4_C_SIZE_T * C_SIZEOF(src(1))
ans = C_Memcpy(C_LOC(dest), C_LOC(src), n)
CALL OK(ALL(dest .EQ. src), "C_Memcpy: all values")
CALL OK(C_ASSOCIATED(ans, C_LOC(dest)), "C_Memcpy: returns dest")

! Test 2: copy the first two values
dest = 0_I4B
n = 2_C_SIZE_T * C_SIZEOF(src(1))
ans = C_Memcpy(C_LOC(dest), C_LOC(src), n)
CALL OK(ALL(dest .EQ. [1_I4B, -2_I4B, 0_I4B, 0_I4B]), &
        "C_Memcpy: two values")

! Test 3: n = 0 changes nothing
dest = 7_I4B
ans = C_Memcpy(C_LOC(dest), C_LOC(src), 0_C_SIZE_T)
CALL OK(ALL(dest .EQ. 7_I4B), "C_Memcpy: n = 0")

END PROGRAM main

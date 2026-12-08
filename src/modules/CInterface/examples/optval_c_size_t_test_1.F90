!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing optval_c_size_t for INTEGER(I4B) and INTEGER(C_SIZE_T)

PROGRAM main
USE CInterface, ONLY: optval_c_size_t
USE GlobalData, ONLY: I4B
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: I4B arguments, the result has the kind C_SIZE_T
CALL OK(optval_c_size_t(3_I4B) .EQ. 3_C_SIZE_T, &
        "optval_c_size_t: I4B default")
CALL OK(optval_c_size_t(3_I4B, 4_I4B) .EQ. 4_C_SIZE_T, &
        "optval_c_size_t: I4B option")
CALL OK(KIND(optval_c_size_t(3_I4B)) .EQ. C_SIZE_T, &
        "optval_c_size_t: kind of the result")

! Test 2: C_SIZE_T arguments
CALL OK(optval_c_size_t(3_C_SIZE_T) .EQ. 3_C_SIZE_T, &
        "optval_c_size_t: C_SIZE_T default")
CALL OK(optval_c_size_t(3_C_SIZE_T, 4_C_SIZE_T) .EQ. 4_C_SIZE_T, &
        "optval_c_size_t: C_SIZE_T option")

END PROGRAM main

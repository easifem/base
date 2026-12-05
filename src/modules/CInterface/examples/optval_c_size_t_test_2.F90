!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Testing optval_c_size_t for INTEGER(INT32) and INTEGER(INT64)
!
! The specifics take INT32 and INT64 arguments.
! So the generic name is not ambiguous when I4B is INT64.

PROGRAM main
USE CInterface, ONLY: optval_c_size_t
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: INT32 arguments, the result has the kind C_SIZE_T
CALL OK(optval_c_size_t(3_INT32) .EQ. 3_C_SIZE_T, &
        "optval_c_size_t: INT32 default")
CALL OK(optval_c_size_t(3_INT32, 4_INT32) .EQ. 4_C_SIZE_T, &
        "optval_c_size_t: INT32 option")
CALL OK(KIND(optval_c_size_t(3_INT32)) .EQ. C_SIZE_T, &
        "optval_c_size_t: INT32 kind of the result")

! Test 2: INT64 arguments, the result has the kind C_SIZE_T
CALL OK(optval_c_size_t(3_INT64) .EQ. 3_C_SIZE_T, &
        "optval_c_size_t: INT64 default")
CALL OK(optval_c_size_t(3_INT64, 4_INT64) .EQ. 4_C_SIZE_T, &
        "optval_c_size_t: INT64 option")
CALL OK(KIND(optval_c_size_t(3_INT64)) .EQ. C_SIZE_T, &
        "optval_c_size_t: INT64 kind of the result")

! Test 3: I4B and C_SIZE_T arguments resolve with any I4B setting
CALL OK(optval_c_size_t(3_I4B, 5_I4B) .EQ. 5_C_SIZE_T, &
        "optval_c_size_t: I4B option")
CALL OK(optval_c_size_t(3_C_SIZE_T, 6_C_SIZE_T) .EQ. 6_C_SIZE_T, &
        "optval_c_size_t: C_SIZE_T option")

END PROGRAM main

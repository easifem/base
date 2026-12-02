!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing optval_c_bool, the result is the integer 0 or 1

PROGRAM main
USE CInterface, ONLY: optval_c_bool
USE ISO_C_BINDING, ONLY: C_INT
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: without option the default is returned
CALL OK(optval_c_bool(.TRUE.) .EQ. 1_C_INT, &
        "optval_c_bool: default is true")
CALL OK(optval_c_bool(.FALSE.) .EQ. 0_C_INT, &
        "optval_c_bool: default is false")

! Test 2: a present option is returned
CALL OK(optval_c_bool(.TRUE., .FALSE.) .EQ. 0_C_INT, &
        "optval_c_bool: option is false")
CALL OK(optval_c_bool(.FALSE., .TRUE.) .EQ. 1_C_INT, &
        "optval_c_bool: option is true")

END PROGRAM main

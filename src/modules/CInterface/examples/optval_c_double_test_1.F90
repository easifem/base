!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing optval_c_double for REAL(DFP)

PROGRAM main
USE CInterface, ONLY: optval_c_double
USE GlobalData, ONLY: DFP
USE ISO_C_BINDING, ONLY: C_DOUBLE
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: without option the default is returned
CALL OK(optval_c_double(1.5_DFP) .EQ. 1.5_C_DOUBLE, &
        "optval_c_double: default")

! Test 2: a present option is returned
CALL OK(optval_c_double(1.5_DFP, -2.5_C_DOUBLE) .EQ. -2.5_C_DOUBLE, &
        "optval_c_double: option")

! Test 3: the result has the kind C_DOUBLE
CALL OK(KIND(optval_c_double(1.5_DFP)) .EQ. C_DOUBLE, &
        "optval_c_double: kind of the result")

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Access

PROGRAM main
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemInterface, ONLY: C_Access
USE SystemOptions, ONLY: F_OK
USE SystemOptions, ONLY: R_OK
USE SystemOptions, ONLY: X_OK
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: an existing directory
CALL OK(C_Access("/tmp"//C_NULL_CHAR, F_OK) .EQ. 0, "C_Access: exists")

! Test 2: the values can be combined
CALL OK(C_Access("/tmp"//C_NULL_CHAR, IOR(R_OK, X_OK)) .EQ. 0, &
        "C_Access: read and search")

! Test 3: a file that does not exist
CALL OK(C_Access("/easifem_no_such_file"//C_NULL_CHAR, F_OK) .EQ. -1, &
        "C_Access: does not exist")
END PROGRAM main

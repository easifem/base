!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Issock

PROGRAM main
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemInterface, ONLY: C_Issock
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a directory is not a socket
CALL OK(C_Issock("/tmp"//C_NULL_CHAR) .EQ. 0, "C_Issock: directory")

! Test 2: a file that does not exist
CALL OK(C_Issock("/easifem_no_such_file"//C_NULL_CHAR) .EQ. 0, &
        "C_Issock: does not exist")
END PROGRAM main

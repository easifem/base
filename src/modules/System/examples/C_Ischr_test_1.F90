!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Ischr

PROGRAM main
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemInterface, ONLY: C_Ischr
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: /dev/null is a character device
CALL OK(C_Ischr("/dev/null"//C_NULL_CHAR) .EQ. 1, "C_Ischr: /dev/null")

! Test 2: a directory is not a character device
CALL OK(C_Ischr("/tmp"//C_NULL_CHAR) .EQ. 0, "C_Ischr: directory")

! Test 3: a file that does not exist
CALL OK(C_Ischr("/easifem_no_such_file"//C_NULL_CHAR) .EQ. 0, &
        "C_Ischr: does not exist")
END PROGRAM main

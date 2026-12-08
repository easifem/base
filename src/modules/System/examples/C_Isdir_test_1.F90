!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Isdir

PROGRAM main
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemInterface, ONLY: C_Isdir
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a directory
CALL OK(C_Isdir("/tmp"//C_NULL_CHAR) .EQ. 1, "C_Isdir: directory")

! Test 2: /dev/null is not a directory
CALL OK(C_Isdir("/dev/null"//C_NULL_CHAR) .EQ. 0, "C_Isdir: /dev/null")

! Test 3: a directory that does not exist
CALL OK(C_Isdir("/easifem_no_such_dir"//C_NULL_CHAR) .EQ. 0, &
        "C_Isdir: does not exist")
END PROGRAM main

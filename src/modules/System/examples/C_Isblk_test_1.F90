!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Isblk

PROGRAM main
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemInterface, ONLY: C_Isblk
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: /dev/null is a character device, not a block device
CALL OK(C_Isblk("/dev/null"//C_NULL_CHAR) .EQ. 0, "C_Isblk: /dev/null")

! Test 2: a directory is not a block device
CALL OK(C_Isblk("/tmp"//C_NULL_CHAR) .EQ. 0, "C_Isblk: directory")

! Test 3: a file that does not exist
CALL OK(C_Isblk("/easifem_no_such_file"//C_NULL_CHAR) .EQ. 0, &
        "C_Isblk: does not exist")
END PROGRAM main

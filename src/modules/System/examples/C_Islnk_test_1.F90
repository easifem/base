!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Islnk

PROGRAM main
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemFile_Method, ONLY: System_Unlink
USE SystemInterface, ONLY: C_Islnk
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_C_Islnk_test_1"
INTEGER :: ierr

! Test 1: a symbolic link, also when its target does not exist
ierr = System_Unlink(fname)
CALL EXECUTE_COMMAND_LINE("ln -s /easifem_no_such_file "//fname)
CALL OK(C_Islnk(fname//C_NULL_CHAR) .EQ. 1, "C_Islnk: symbolic link")

! Test 2: the root directory is not a symbolic link
CALL OK(C_Islnk("/"//C_NULL_CHAR) .EQ. 0, "C_Islnk: directory")

! Test 3: a file that does not exist
ierr = System_Unlink(fname)
CALL OK(C_Islnk(fname//C_NULL_CHAR) .EQ. 0, "C_Islnk: does not exist")
END PROGRAM main

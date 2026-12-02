!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Islnk

PROGRAM main
USE SystemEnquiry_Method, ONLY: System_Islnk
USE SystemFile_Method, ONLY: System_Unlink
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_System_Islnk_test_1"
INTEGER :: ierr

! Test 1: a symbolic link, also when its target does not exist
ierr = System_Unlink(fname)
CALL EXECUTE_COMMAND_LINE("ln -s /easifem_no_such_file "//fname)
CALL OK(System_Islnk(fname), "System_Islnk: symbolic link")

! Test 2: the root directory is not a symbolic link
CALL OK(.NOT. System_Islnk("/"), "System_Islnk: directory")

! Test 3: a file that does not exist
ierr = System_Unlink(fname)
CALL OK(.NOT. System_Islnk(fname), "System_Islnk: does not exist")
END PROGRAM main

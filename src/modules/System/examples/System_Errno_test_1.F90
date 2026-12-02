!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Errno

PROGRAM main
USE ISO_C_BINDING, ONLY: C_INT
USE SystemFile_Method, ONLY: System_Unlink
USE SystemInterface, ONLY: System_Errno
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_INT) :: ierr, errNum

! Test 1: ENOENT (2) after removing a file that does not exist
ierr = System_Unlink("/tmp/easifem_no_such_dir/no_such_file")
errNum = System_Errno()
CALL OK(ierr .EQ. -1, "System_Errno: System_Unlink fails")
CALL OK(errNum .EQ. 2, "System_Errno: no such file")
END PROGRAM main

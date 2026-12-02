!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Perror

PROGRAM main
USE SystemFile_Method, ONLY: System_Unlink
USE SystemProcess_Method, ONLY: System_Perror
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER :: ierr

! Test 1: writes the message of the last C error to stderr
ierr = System_Unlink("/easifem_no_such_file")
CALL System_Perror("System_Perror_test_1")
CALL OK(ierr .EQ. -1, "System_Perror: returns")
END PROGRAM main

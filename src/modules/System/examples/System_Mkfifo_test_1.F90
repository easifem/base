!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Mkfifo

PROGRAM main
USE SystemEnquiry_Method, ONLY: System_Isfifo
USE SystemFile_Method, ONLY: System_Mkfifo
USE SystemFile_Method, ONLY: System_Unlink
USE SystemOptions, ONLY: R_USR
USE SystemOptions, ONLY: W_USR
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_System_Mkfifo_test_1"
INTEGER :: ierr

ierr = System_Unlink(fname)

! Test 1: creates a named pipe
ierr = System_Mkfifo(fname, IOR(R_USR, W_USR))
CALL OK(ierr .EQ. 0, "System_Mkfifo: returns zero")
CALL OK(System_Isfifo(fname), "System_Mkfifo: named pipe exists")

! Test 2: the name already exists
ierr = System_Mkfifo(fname, IOR(R_USR, W_USR))
CALL OK(ierr .EQ. -1, "System_Mkfifo: name exists")

ierr = System_Unlink(fname)
END PROGRAM main

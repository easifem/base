!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Isfifo

PROGRAM main
USE SystemEnquiry_Method, ONLY: System_Isfifo
USE SystemFile_Method, ONLY: System_Mkfifo
USE SystemFile_Method, ONLY: System_Unlink
USE SystemOptions, ONLY: RWX_U
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_System_Isfifo_test_1"
INTEGER :: ierr

ierr = System_Unlink(fname)
ierr = System_Mkfifo(fname, RWX_U)

! Test 1: a named pipe; trailing spaces are ignored
CALL OK(System_Isfifo(fname//"  "), "System_Isfifo: named pipe")

! Test 2: a directory is not a named pipe
CALL OK(.NOT. System_Isfifo("/tmp"), "System_Isfifo: directory")

! Test 3: a file that does not exist
ierr = System_Unlink(fname)
CALL OK(.NOT. System_Isfifo(fname), "System_Isfifo: does not exist")
END PROGRAM main

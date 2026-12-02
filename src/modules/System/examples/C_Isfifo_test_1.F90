!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Isfifo

PROGRAM main
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemFile_Method, ONLY: System_Mkfifo
USE SystemFile_Method, ONLY: System_Unlink
USE SystemInterface, ONLY: C_Isfifo
USE SystemOptions, ONLY: RWX_U
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_C_Isfifo_test_1"
INTEGER :: ierr

ierr = System_Unlink(fname)
ierr = System_Mkfifo(fname, RWX_U)

! Test 1: a named pipe
CALL OK(C_Isfifo(fname//C_NULL_CHAR) .EQ. 1, "C_Isfifo: named pipe")

! Test 2: a directory is not a named pipe
CALL OK(C_Isfifo("/tmp"//C_NULL_CHAR) .EQ. 0, "C_Isfifo: directory")

! Test 3: a file that does not exist
CALL OK(C_Isfifo("/easifem_no_such_file"//C_NULL_CHAR) .EQ. 0, &
        "C_Isfifo: does not exist")

ierr = System_Unlink(fname)
END PROGRAM main

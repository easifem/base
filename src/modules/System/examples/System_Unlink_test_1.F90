!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Unlink

PROGRAM main
USE SystemEnquiry_Method, ONLY: System_Isreg
USE SystemFile_Method, ONLY: System_Unlink
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_System_Unlink_test_1"
INTEGER :: ierr, unitNo

OPEN (newunit=unitNo, file=fname, status="REPLACE")
CLOSE (unitNo)

! Test 1: removes the file; trailing spaces are ignored
ierr = System_Unlink(fname//"  ")
CALL OK(ierr .EQ. 0, "System_Unlink: returns zero")
CALL OK(.NOT. System_Isreg(fname), "System_Unlink: file is removed")

! Test 2: the file does not exist any more
ierr = System_Unlink(fname)
CALL OK(ierr .EQ. -1, "System_Unlink: no such file")
END PROGRAM main

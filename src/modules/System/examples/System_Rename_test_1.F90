!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Rename

PROGRAM main
USE SystemEnquiry_Method, ONLY: System_Isreg
USE SystemFile_Method, ONLY: System_Rename
USE SystemFile_Method, ONLY: System_Unlink
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_System_Rename_test_1"
CHARACTER(*), PARAMETER :: newName = "/tmp/easifem_System_Rename_test_1_b"
INTEGER :: ierr, unitNo

OPEN (newunit=unitNo, file=fname, status="REPLACE")
CLOSE (unitNo)

! Test 1: the file has the new name only
ierr = System_Rename(fname, newName)
CALL OK(ierr .EQ. 0, "System_Rename: returns zero")
CALL OK(System_Isreg(newName), "System_Rename: new name exists")
CALL OK(.NOT. System_Isreg(fname), "System_Rename: old name is gone")

! Test 2: the old name does not exist any more
ierr = System_Rename(fname, newName)
CALL OK(ierr .NE. 0, "System_Rename: no such file")

ierr = System_Unlink(newName)
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Rename

PROGRAM main
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemEnquiry_Method, ONLY: System_Isreg
USE SystemFile_Method, ONLY: System_Unlink
USE SystemInterface, ONLY: C_Rename
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_C_Rename_test_1"
CHARACTER(*), PARAMETER :: newName = "/tmp/easifem_C_Rename_test_1_new"
INTEGER(C_INT) :: ierr
INTEGER :: unitNo

OPEN (newunit=unitNo, file=fname, status="REPLACE")
CLOSE (unitNo)

! Test 1: the file has the new name only
ierr = C_Rename(fname//C_NULL_CHAR, newName//C_NULL_CHAR)
CALL OK(ierr .EQ. 0, "C_Rename: returns zero")
CALL OK(System_Isreg(newName), "C_Rename: new name exists")
CALL OK(.NOT. System_Isreg(fname), "C_Rename: old name is gone")

! Test 2: the old name does not exist any more
ierr = C_Rename(fname//C_NULL_CHAR, newName//C_NULL_CHAR)
CALL OK(ierr .NE. 0, "C_Rename: no such file")

ierr = System_Unlink(newName)
END PROGRAM main

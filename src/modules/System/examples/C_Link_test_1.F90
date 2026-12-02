!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Link

PROGRAM main
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemEnquiry_Method, ONLY: System_Isreg
USE SystemFile_Method, ONLY: System_Unlink
USE SystemInterface, ONLY: C_Link
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_C_Link_test_1"
CHARACTER(*), PARAMETER :: lname = "/tmp/easifem_C_Link_test_1_new"
INTEGER(C_INT) :: ierr
INTEGER :: unitNo

OPEN (newunit=unitNo, file=fname, status="REPLACE")
CLOSE (unitNo)
ierr = System_Unlink(lname)

! Test 1: creates a new name for the file
ierr = C_Link(fname//C_NULL_CHAR, lname//C_NULL_CHAR)
CALL OK(ierr .EQ. 0, "C_Link: returns zero")
CALL OK(System_Isreg(lname), "C_Link: new name exists")

! Test 2: the new name already exists
ierr = C_Link(fname//C_NULL_CHAR, lname//C_NULL_CHAR)
CALL OK(ierr .EQ. -1, "C_Link: name exists")

ierr = System_Unlink(lname)
ierr = System_Unlink(fname)
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Unlink

PROGRAM main
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemEnquiry_Method, ONLY: System_Isreg
USE SystemInterface, ONLY: C_Unlink
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_C_Unlink_test_1"
INTEGER(C_INT) :: ierr
INTEGER :: unitNo

OPEN (newunit=unitNo, file=fname, status="REPLACE")
CLOSE (unitNo)

! Test 1: removes the file
ierr = C_Unlink(fname//C_NULL_CHAR)
CALL OK(ierr .EQ. 0, "C_Unlink: returns zero")
CALL OK(.NOT. System_Isreg(fname), "C_Unlink: file is removed")

! Test 2: the file does not exist any more
ierr = C_Unlink(fname//C_NULL_CHAR)
CALL OK(ierr .EQ. -1, "C_Unlink: no such file")
END PROGRAM main

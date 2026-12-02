!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Isreg

PROGRAM main
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemFile_Method, ONLY: System_Unlink
USE SystemInterface, ONLY: C_Isreg
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_C_Isreg_test_1"
INTEGER :: ierr, unitNo

OPEN (newunit=unitNo, file=fname, status="REPLACE")
CLOSE (unitNo)

! Test 1: a regular file
CALL OK(C_Isreg(fname//C_NULL_CHAR) .EQ. 1, "C_Isreg: regular file")

! Test 2: a directory is not a regular file
CALL OK(C_Isreg("/tmp"//C_NULL_CHAR) .EQ. 0, "C_Isreg: directory")

! Test 3: a file that does not exist
ierr = System_Unlink(fname)
CALL OK(C_Isreg(fname//C_NULL_CHAR) .EQ. 0, "C_Isreg: does not exist")
END PROGRAM main

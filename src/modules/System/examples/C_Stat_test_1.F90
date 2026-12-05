!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Stat

PROGRAM main
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_LONG
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemFile_Method, ONLY: System_Unlink
USE SystemInterface, ONLY: C_Stat
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_C_Stat_test_1"
INTEGER(C_LONG) :: values(13)
INTEGER(C_INT) :: ierr
INTEGER :: unitNo

OPEN (newunit=unitNo, file=fname, status="REPLACE")
WRITE (unitNo, "(A)") "hello"
CLOSE (unitNo)

! Test 1: the size of the file is 6 bytes
CALL C_Stat(fname//C_NULL_CHAR, values, ierr, 0_C_INT)
CALL OK(ierr .EQ. 0, "C_Stat: no error")
CALL OK(values(8) .EQ. 6, "C_Stat: file size")

! Test 2: the file does not exist any more
ierr = System_Unlink(fname)
CALL C_Stat(fname//C_NULL_CHAR, values, ierr, 0_C_INT)
CALL OK(ierr .NE. 0, "C_Stat: no such file")
END PROGRAM main

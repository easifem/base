!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing C_Stat with the report switched on

! With cdebug = 1 the output shows a report that starts with
! "Information for /tmp/easifem_C_Stat_test_2".

PROGRAM main
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_LONG
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemFile_Method, ONLY: System_Unlink
USE SystemInterface, ONLY: C_Stat
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_C_Stat_test_2"
INTEGER(C_LONG) :: values(13)
INTEGER(C_INT) :: ierr
INTEGER :: unitNo

OPEN (newunit=unitNo, file=fname, status="REPLACE", action="WRITE")
WRITE (unitNo, "(A)") "hello"
CLOSE (unitNo)

! Test 1: the report does not change the values
values = -1
CALL C_Stat(fname//C_NULL_CHAR, values, ierr, 1_C_INT)
CALL OK(ierr .EQ. 0, "C_Stat: no error with report")
CALL OK(values(8) .EQ. 6, "C_Stat: file size with report")

ierr = System_Unlink(fname)
END PROGRAM main

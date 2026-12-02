!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Utime

PROGRAM main
USE GlobalData, ONLY: INT64
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemFile_Method, ONLY: System_Unlink
USE SystemInterface, ONLY: C_Utime
USE SystemProcess_Method, ONLY: System_Stat
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_C_Utime_test_1"
INTEGER(INT64) :: values(13)
INTEGER(C_INT) :: ierr, times(2)
INTEGER :: unitNo

OPEN (newunit=unitNo, file=fname, status="REPLACE")
CLOSE (unitNo)
times = [100000_C_INT, 200000_C_INT]

! Test 1: sets the access time and the modification time
ierr = C_Utime(fname//C_NULL_CHAR, times)
CALL OK(ierr .EQ. 0, "C_Utime: returns zero")
CALL System_Stat(fname, values)
CALL OK(ALL(values(9:10) .EQ. times), "C_Utime: times of the file")

! Test 2: a file that does not exist
ierr = C_Utime("/easifem_no_such_file"//C_NULL_CHAR, times)
CALL OK(ierr .EQ. -1, "C_Utime: no such file")

ierr = System_Unlink(fname)
END PROGRAM main

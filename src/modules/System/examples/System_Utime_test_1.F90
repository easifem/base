!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Utime

PROGRAM main
USE GlobalData, ONLY: INT64
USE System_Utility, ONLY: TimeStamp
USE SystemFile_Method, ONLY: System_Unlink
USE SystemFile_Method, ONLY: System_Utime
USE SystemProcess_Method, ONLY: System_Stat
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_System_Utime_test_1"
INTEGER(INT64) :: values(13), now
INTEGER :: ierr, unitNo
LOGICAL :: isok

OPEN (newunit=unitNo, file=fname, status="REPLACE")
CLOSE (unitNo)

! Test 1: sets the access time and the modification time
isok = System_Utime(fname, [100000, 200000])
CALL OK(isok, "System_Utime: returns true")
CALL System_Stat(fname, values)
CALL OK(values(9) .EQ. 100000 .AND. values(10) .EQ. 200000, &
        "System_Utime: times of the file")

! Test 2: without times, both are set to the current time
isok = System_Utime(fname)
now = TimeStamp()
CALL System_Stat(fname, values)
CALL OK(isok .AND. ALL(ABS(values(9:10) - now) .LE. 2), &
        "System_Utime: current time")

! Test 3: a file that does not exist
ierr = System_Unlink(fname)
isok = System_Utime(fname)
CALL OK(.NOT. isok, "System_Utime: no such file")
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Stat

PROGRAM main
USE GlobalData, ONLY: INT64
USE SystemFile_Method, ONLY: System_Chmod
USE SystemFile_Method, ONLY: System_Unlink
USE SystemFile_Method, ONLY: System_Utime
USE SystemInterface, ONLY: System_Geteuid
USE SystemProcess_Method, ONLY: System_Perm
USE SystemProcess_Method, ONLY: System_Stat
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_System_Stat_test_1"
INTEGER(INT64) :: values(13)
INTEGER :: ierr, unitNo
LOGICAL :: isok

OPEN (newunit=unitNo, file=fname, status="REPLACE")
WRITE (unitNo, "(A)") "hello"
CLOSE (unitNo)
ierr = System_Chmod(fname, INT(O'640'))
isok = System_Utime(fname, [100000, 200000])

CALL System_Stat(fname, values, ierr)
CALL OK(ierr .EQ. 0, "System_Stat: ierr is zero")

! Test 1: type and permissions
CALL OK(System_Perm(values(3)) .EQ. "-rw-r----- ---", "System_Stat: mode")

! Test 2: number of links, owner and size
CALL OK(values(4) .EQ. 1, "System_Stat: number of links")
CALL OK(values(5) .EQ. System_Geteuid(), "System_Stat: owner")
CALL OK(values(8) .EQ. 6, "System_Stat: size")

! Test 3: access time and modification time
CALL OK(values(9) .EQ. 100000, "System_Stat: access time")
CALL OK(values(10) .EQ. 200000, "System_Stat: modification time")

! Test 4: a file that does not exist
ierr = System_Unlink(fname)
CALL System_Stat(fname, values, ierr)
CALL OK(ierr .NE. 0, "System_Stat: no such file")
END PROGRAM main

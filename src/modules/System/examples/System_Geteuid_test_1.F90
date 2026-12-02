!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Geteuid

PROGRAM main
USE GlobalData, ONLY: INT64
USE SystemFile_Method, ONLY: System_Unlink
USE SystemInterface, ONLY: System_Geteuid
USE SystemProcess_Method, ONLY: System_Stat
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_System_Geteuid_test_1"
INTEGER(INT64) :: values(13)
INTEGER :: unitNo, ierr

! Test 1: a new file belongs to the effective user
OPEN (newunit=unitNo, file=fname, status="REPLACE")
CLOSE (unitNo)
CALL System_Stat(fname, values, ierr)
CALL OK(ierr .EQ. 0 .AND. values(5) .EQ. System_Geteuid(), &
        "System_Geteuid: owner of a new file")

ierr = System_Unlink(fname)
END PROGRAM main

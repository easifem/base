!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Link

PROGRAM main
USE GlobalData, ONLY: INT64
USE SystemFile_Method, ONLY: System_Link
USE SystemFile_Method, ONLY: System_Unlink
USE SystemProcess_Method, ONLY: System_Stat
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_System_Link_test_1"
CHARACTER(*), PARAMETER :: lname = "/tmp/easifem_System_Link_test_1_new"
INTEGER(INT64) :: val1(13), val2(13)
INTEGER :: ierr, unitNo

OPEN (newunit=unitNo, file=fname, status="REPLACE")
CLOSE (unitNo)
ierr = System_Unlink(lname)

! Test 1: both names refer to the same file, which has two links
ierr = System_Link(fname, lname)
CALL OK(ierr .EQ. 0, "System_Link: returns zero")
CALL System_Stat(fname, val1)
CALL System_Stat(lname, val2)
CALL OK(val1(2) .EQ. val2(2), "System_Link: same inode")
CALL OK(val1(4) .EQ. 2, "System_Link: number of links")

! Test 2: the new name already exists
ierr = System_Link(fname, lname)
CALL OK(ierr .EQ. -1, "System_Link: name exists")

ierr = System_Unlink(lname)
ierr = System_Unlink(fname)
END PROGRAM main

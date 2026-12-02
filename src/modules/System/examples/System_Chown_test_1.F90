!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Chown

PROGRAM main
USE SystemFile_Method, ONLY: System_Chown
USE SystemFile_Method, ONLY: System_Unlink
USE SystemInterface, ONLY: System_Getegid
USE SystemInterface, ONLY: System_Geteuid
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_System_Chown_test_1"
INTEGER :: ierr, unitNo
LOGICAL :: isok

OPEN (newunit=unitNo, file=fname, status="REPLACE")
CLOSE (unitNo)

! Test 1: the owner can set the owner and group it already has
isok = System_Chown(fname, System_Geteuid(), System_Getegid())
CALL OK(isok, "System_Chown: own file")

! Test 2: a file that does not exist
ierr = System_Unlink(fname)
isok = System_Chown(fname, System_Geteuid(), System_Getegid())
CALL OK(.NOT. isok, "System_Chown: no such file")
END PROGRAM main

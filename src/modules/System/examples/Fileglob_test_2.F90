!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Fileglob with a long pattern

PROGRAM main
USE SystemFile_Method, ONLY: Fileglob
USE SystemFile_Method, ONLY: System_Unlink
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_Fileglob_test_2"
CHARACTER(256), POINTER :: list(:) => NULL()
INTEGER :: ierr, unitNo

OPEN (newunit=unitNo, file=fname, status="REPLACE")
CLOSE (unitNo)

! Test 1: a pattern with more than 255 characters
CALL Fileglob(REPEAT(fname//" ", 12), list)
CALL OK(SIZE(list) .EQ. 12, "Fileglob: long pattern")
DEALLOCATE (list)

ierr = System_Unlink(fname)
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Fileglob

PROGRAM main
USE SystemFile_Method, ONLY: Fileglob
USE SystemFile_Method, ONLY: System_Unlink
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: prefix = "/tmp/easifem_Fileglob_test_1"
CHARACTER(256), POINTER :: list(:) => NULL()
INTEGER :: ierr, unitNo

OPEN (newunit=unitNo, file=prefix//"_a.txt", status="REPLACE")
CLOSE (unitNo)
OPEN (newunit=unitNo, file=prefix//"_b.txt", status="REPLACE")
CLOSE (unitNo)

! Test 1: finds the two files
CALL Fileglob(prefix//"_*.txt", list)
CALL OK(SIZE(list) .EQ. 2, "Fileglob: number of files")
CALL OK(ANY(list .EQ. prefix//"_a.txt"), "Fileglob: first file")
CALL OK(ANY(list .EQ. prefix//"_b.txt"), "Fileglob: second file")
DEALLOCATE (list)

! Test 2: the list is empty if no file matches
CALL Fileglob(prefix//"_*.easifem_no", list)
CALL OK(SIZE(list) .EQ. 0, "Fileglob: no match")
DEALLOCATE (list)

ierr = System_Unlink(prefix//"_a.txt")
ierr = System_Unlink(prefix//"_b.txt")
END PROGRAM main

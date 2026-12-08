!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Isreg

PROGRAM main
USE SystemEnquiry_Method, ONLY: System_Isreg
USE SystemFile_Method, ONLY: System_Unlink
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_System_Isreg_test_1"
LOGICAL :: ans(3)
INTEGER :: ierr, unitNo

OPEN (newunit=unitNo, file=fname, status="REPLACE")
CLOSE (unitNo)

! Test 1: a regular file; trailing spaces are ignored
CALL OK(System_Isreg(fname//"  "), "System_Isreg: regular file")

! Test 2: the function is elemental
ans = System_Isreg([CHARACTER(64) :: fname, "/tmp", "/dev/null"])
CALL OK(ALL(ans .EQV. [.TRUE., .FALSE., .FALSE.]), &
        "System_Isreg: elemental")

! Test 3: a file that does not exist
ierr = System_Unlink(fname)
CALL OK(.NOT. System_Isreg(fname), "System_Isreg: does not exist")
END PROGRAM main

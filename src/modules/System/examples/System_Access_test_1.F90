!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Access

PROGRAM main
USE SystemEnquiry_Method, ONLY: System_Access
USE SystemFile_Method, ONLY: System_Chmod
USE SystemFile_Method, ONLY: System_Unlink
USE SystemInterface, ONLY: System_Getuid
USE SystemOptions, ONLY: F_OK
USE SystemOptions, ONLY: R_OK
USE SystemOptions, ONLY: W_OK
USE SystemOptions, ONLY: X_OK
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_System_Access_test_1"
INTEGER :: ierr, unitNo

OPEN (newunit=unitNo, file=fname, status="REPLACE")
CLOSE (unitNo)
ierr = System_Chmod(fname, INT(O'600'))

! Test 1: the file exists; trailing spaces are ignored
CALL OK(System_Access(fname//"   ", F_OK), "System_Access: exists")

! Test 2: the values can be combined
CALL OK(System_Access(fname, IOR(R_OK, W_OK)), &
        "System_Access: read and write")

! Test 3: the file cannot be executed
CALL OK(.NOT. System_Access(fname, X_OK), "System_Access: not executable")

! Test 4: no write permission (root can always write)
ierr = System_Chmod(fname, INT(O'400'))
CALL OK(System_Getuid() .EQ. 0 .OR. .NOT. System_Access(fname, W_OK), &
        "System_Access: read only")

! Test 5: the function is elemental
CALL OK(ALL(System_Access("/tmp", [F_OK, R_OK, X_OK])), &
        "System_Access: elemental")

! Test 6: a file that does not exist
ierr = System_Unlink(fname)
CALL OK(.NOT. System_Access(fname, F_OK), "System_Access: no such file")
END PROGRAM main

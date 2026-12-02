!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Chmod

PROGRAM main
USE GlobalData, ONLY: INT64
USE SystemFile_Method, ONLY: System_Chmod
USE SystemFile_Method, ONLY: System_Unlink
USE SystemOptions, ONLY: R_GRP
USE SystemOptions, ONLY: R_USR
USE SystemOptions, ONLY: W_USR
USE SystemProcess_Method, ONLY: System_Stat
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_System_Chmod_test_1"
INTEGER(INT64) :: values(13)
INTEGER :: ierr, unitNo

OPEN (newunit=unitNo, file=fname, status="REPLACE")
CLOSE (unitNo)

! Test 1: the mode is given as a number
ierr = System_Chmod(fname, INT(O'755'))
CALL OK(ierr .EQ. 0, "System_Chmod: returns zero")
CALL System_Stat(fname, values)
CALL OK(IAND(values(3), INT(O'777', INT64)) .EQ. INT(O'755', INT64), &
        "System_Chmod: mode 755")

! Test 2: the mode is a combination of the mode variables
ierr = System_Chmod(fname, IANY([R_USR, W_USR, R_GRP]))
CALL System_Stat(fname, values)
CALL OK(IAND(values(3), INT(O'777', INT64)) .EQ. INT(O'640', INT64), &
        "System_Chmod: mode 640")

! Test 3: a file that does not exist
ierr = System_Unlink(fname)
ierr = System_Chmod(fname, INT(O'755'))
CALL OK(ierr .EQ. -1, "System_Chmod: no such file")
END PROGRAM main

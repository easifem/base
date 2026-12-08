!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Chmod

PROGRAM main
USE GlobalData, ONLY: INT64
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemFile_Method, ONLY: System_Unlink
USE SystemInterface, ONLY: C_Chmod
USE SystemProcess_Method, ONLY: System_Stat
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_C_Chmod_test_1"
INTEGER(INT64) :: values(13)
INTEGER(C_INT) :: ierr
INTEGER :: unitNo

OPEN (newunit=unitNo, file=fname, status="REPLACE")
CLOSE (unitNo)

! Test 1: sets the permission bits
ierr = C_Chmod(fname//C_NULL_CHAR, INT(O'640', C_INT))
CALL OK(ierr .EQ. 0, "C_Chmod: returns zero")
CALL System_Stat(fname, values)
CALL OK(IAND(values(3), INT(O'777', INT64)) .EQ. INT(O'640', INT64), &
        "C_Chmod: permission bits")

! Test 2: a file that does not exist
ierr = C_Chmod("/easifem_no_such_file"//C_NULL_CHAR, INT(O'640', C_INT))
CALL OK(ierr .EQ. -1, "C_Chmod: no such file")

ierr = System_Unlink(fname)
END PROGRAM main

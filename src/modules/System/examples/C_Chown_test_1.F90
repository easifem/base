!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Chown

PROGRAM main
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemFile_Method, ONLY: System_Unlink
USE SystemInterface, ONLY: C_Chown
USE SystemInterface, ONLY: System_Getegid
USE SystemInterface, ONLY: System_Geteuid
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_C_Chown_test_1"
INTEGER(C_INT) :: ierr
INTEGER :: unitNo

OPEN (newunit=unitNo, file=fname, status="REPLACE")
CLOSE (unitNo)

! Test 1: the owner can set the owner and group it already has
ierr = C_Chown(fname//C_NULL_CHAR, System_Geteuid(), System_Getegid())
CALL OK(ierr .EQ. 0, "C_Chown: own file")

! Test 2: -1 keeps the owner and the group
ierr = C_Chown(fname//C_NULL_CHAR, -1_C_INT, -1_C_INT)
CALL OK(ierr .EQ. 0, "C_Chown: no change")

! Test 3: a file that does not exist
ierr = C_Chown("/easifem_no_such_file"//C_NULL_CHAR, -1_C_INT, -1_C_INT)
CALL OK(ierr .EQ. -1, "C_Chown: no such file")

ierr = System_Unlink(fname)
END PROGRAM main

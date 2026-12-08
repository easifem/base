!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Perror

PROGRAM main
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemInterface, ONLY: C_Perror
USE SystemInterface, ONLY: C_Unlink
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER :: ierr

! Test 1: writes the message of the last C error to stderr
ierr = C_Unlink("/easifem_no_such_file"//C_NULL_CHAR)
CALL C_Perror("C_Perror_test_1"//C_NULL_CHAR)
CALL OK(ierr .EQ. -1, "C_Perror: returns")
END PROGRAM main

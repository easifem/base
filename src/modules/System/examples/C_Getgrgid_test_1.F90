!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Getgrgid

PROGRAM main
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_LONG_LONG
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemInterface, ONLY: C_Getgrgid
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(len=1, kind=C_CHAR) :: buf(4097)
INTEGER(C_INT) :: ierr

! Test 1: group 0 has a name (root or wheel)
buf = C_NULL_CHAR
ierr = C_Getgrgid(0_C_LONG_LONG, buf)
CALL OK(ierr .EQ. 0, "C_Getgrgid: returns zero")
CALL OK(buf(1) .NE. C_NULL_CHAR, "C_Getgrgid: name of group 0")
END PROGRAM main

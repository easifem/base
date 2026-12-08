!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Getpwuid

PROGRAM main
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_LONG_LONG
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_NULL_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_SIZE_T
USE System_Utility, ONLY: Arr2Str
USE SystemInterface, ONLY: C_Getpwuid
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(len=1, kind=C_CHAR) :: buf(4097)
INTEGER(C_INT) :: ierr

! Test 1: user 0 is root
buf = C_NULL_CHAR
ierr = C_Getpwuid(0_C_LONG_LONG, buf, INT(SIZE(buf), C_SIZE_T))
CALL OK(ierr .EQ. 0, "C_Getpwuid: returns zero")
CALL OK(TRIM(Arr2Str(buf)) .EQ. "root", "C_Getpwuid: name of user 0")
END PROGRAM main

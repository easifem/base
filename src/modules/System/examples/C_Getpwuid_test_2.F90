!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: C_Getpwuid result for a missing user and a small buffer
!
! Regression test for issue #885: the result was errno, which can be 0
! for a missing user, and the name was copied without a size check.

PROGRAM main
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_LONG_LONG
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_NULL_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_SIZE_T
USE SystemInterface, ONLY: C_Getpwuid
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(len=1, kind=C_CHAR) :: buf(4097)
CHARACTER(len=1, kind=C_CHAR) :: small(4)
INTEGER(C_INT) :: ierr

! Test 1: a missing user gives a nonzero result and an empty name
buf = "x"
ierr = C_Getpwuid(1999999999_C_LONG_LONG, buf, INT(SIZE(buf), C_SIZE_T))
CALL OK(ierr .NE. 0 .AND. buf(1) .EQ. C_NULL_CHAR, &
        "C_Getpwuid: missing user")

! Test 2: a small buffer gets "ro" and C_NULL_CHAR from "root"
small = "x"
ierr = C_Getpwuid(0_C_LONG_LONG, small, 3_C_SIZE_T)
CALL OK(ierr .EQ. 0 .AND. small(1) .EQ. "r" .AND. small(2) .EQ. "o" &
        .AND. small(3) .EQ. C_NULL_CHAR .AND. small(4) .EQ. "x", &
        "C_Getpwuid: name cut to the buffer")
END PROGRAM main

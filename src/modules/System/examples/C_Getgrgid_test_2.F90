!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: C_Getgrgid result for a missing group and a small buffer
!
! Regression test for issue #885: the result was errno, which can be 0
! for a missing group, and the name was copied without a size check.

PROGRAM main
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_LONG_LONG
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_NULL_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_SIZE_T
USE SystemInterface, ONLY: C_Getgrgid
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(len=1, kind=C_CHAR) :: buf(4097)
CHARACTER(len=1, kind=C_CHAR) :: small(4)
INTEGER(C_INT) :: ierr

! Test 1: a missing group gives a nonzero result and an empty name
buf = "x"
ierr = C_Getgrgid(1999999999_C_LONG_LONG, buf, INT(SIZE(buf), C_SIZE_T))
CALL OK(ierr .NE. 0 .AND. buf(1) .EQ. C_NULL_CHAR, &
        "C_Getgrgid: missing group")

! Test 2: a small buffer gets a cut name that ends with C_NULL_CHAR;
! the name of group 0 (root or wheel) has 4 or more characters
small = "x"
ierr = C_Getgrgid(0_C_LONG_LONG, small, 3_C_SIZE_T)
CALL OK(ierr .EQ. 0 .AND. small(1) .NE. C_NULL_CHAR .AND. &
        small(2) .NE. C_NULL_CHAR .AND. small(3) .EQ. C_NULL_CHAR .AND. &
        small(4) .EQ. "x", "C_Getgrgid: name cut to the buffer")
END PROGRAM main

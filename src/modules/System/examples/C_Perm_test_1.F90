!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Perm

PROGRAM main
USE ISO_C_BINDING, ONLY: C_LONG
USE System_Utility, ONLY: C2F_String
USE SystemInterface, ONLY: C_Perm
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a regular file
CALL OK(C2F_String(C_Perm(INT(O'100644', C_LONG))) .EQ. &
        "-rw-r--r-- ---", "C_Perm: regular file")

! Test 2: a directory
CALL OK(C2F_String(C_Perm(INT(O'040755', C_LONG))) .EQ. &
        "drwxr-xr-x ---", "C_Perm: directory")
END PROGRAM main

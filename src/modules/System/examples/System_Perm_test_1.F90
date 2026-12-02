!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Perm

PROGRAM main
USE GlobalData, ONLY: INT64
USE SystemProcess_Method, ONLY: System_Perm
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a regular file
CALL OK(System_Perm(INT(O'100644')) .EQ. "-rw-r--r-- ---", &
        "System_Perm: regular file")

! Test 2: a directory, with a 64-bit mode as given by System_Stat
CALL OK(System_Perm(INT(O'040755', INT64)) .EQ. "drwxr-xr-x ---", &
        "System_Perm: directory")

! Test 3: U, G and S are the set-user-ID, set-group-ID and sticky bits
CALL OK(System_Perm(INT(O'107777')) .EQ. "-rwxrwxrwx UGS", &
        "System_Perm: special bits")

! Test 4: other file types
CALL OK(System_Perm(INT(O'120777')) .EQ. "lrwxrwxrwx ---", &
        "System_Perm: symbolic link")
CALL OK(System_Perm(INT(O'020600')) .EQ. "crw------- ---", &
        "System_Perm: character device")
CALL OK(System_Perm(INT(O'060600')) .EQ. "brw------- ---", &
        "System_Perm: block device")
CALL OK(System_Perm(INT(O'010600')) .EQ. "prw------- ---", &
        "System_Perm: named pipe")

! Test 5: a socket
CALL OK(System_Perm(INT(O'140755')) .EQ. "srwxr-xr-x ---", &
        "System_Perm: socket")
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Realpath

PROGRAM main
USE SystemFile_Method, ONLY: System_Chdir
USE SystemFile_Method, ONLY: System_Realpath
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(:), ALLOCATABLE :: path

! Test 1: removes the dots of a path; trailing spaces are ignored
path = System_Realpath("/usr/./..  ")
CALL OK(path .EQ. "/", "System_Realpath: dots are removed")

! Test 2: a relative path
CALL System_Chdir("/")
path = System_Realpath("usr")
CALL OK(path .EQ. "/usr", "System_Realpath: relative path")

! Test 3: the null character if the path does not exist
path = System_Realpath("/easifem_no_such_file")
CALL OK(path .EQ. CHAR(0), "System_Realpath: no such file")
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Getcwd

PROGRAM main
USE SystemFile_Method, ONLY: System_Chdir
USE SystemFile_Method, ONLY: System_Getcwd
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(:), ALLOCATABLE :: cwd
INTEGER :: ierr

! Test 1: the path is absolute
CALL System_Getcwd(cwd, ierr)
CALL OK(ierr .EQ. 0, "System_Getcwd: ierr is zero")
CALL OK(cwd(1:1) .EQ. "/", "System_Getcwd: absolute path")

! Test 2: the result has the length of the path
CALL System_Chdir("/usr")
CALL System_Getcwd(cwd, ierr)
CALL OK(cwd .EQ. "/usr" .AND. LEN(cwd) .EQ. 4, "System_Getcwd: /usr")
END PROGRAM main

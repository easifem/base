!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Chdir

PROGRAM main
USE SystemFile_Method, ONLY: System_Chdir
USE SystemFile_Method, ONLY: System_Getcwd
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(:), ALLOCATABLE :: cwd
INTEGER :: err, ierr

! Test 1: changes the working directory; trailing spaces are ignored
CALL System_Chdir("/usr   ", err)
CALL System_Getcwd(cwd, ierr)
CALL OK(err .EQ. 0, "System_Chdir: err is zero")
CALL OK(cwd .EQ. "/usr", "System_Chdir: working directory")

! Test 2: a relative path, without err
CALL System_Chdir("..")
CALL System_Getcwd(cwd, ierr)
CALL OK(cwd .EQ. "/", "System_Chdir: relative path")

! Test 3: a directory that does not exist
CALL System_Chdir("/easifem_no_such_dir", err)
CALL System_Getcwd(cwd, ierr)
CALL OK(err .EQ. -1 .AND. cwd .EQ. "/", "System_Chdir: no such directory")
END PROGRAM main

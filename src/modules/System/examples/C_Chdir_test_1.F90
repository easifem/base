!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Chdir

PROGRAM main
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE SystemFile_Method, ONLY: System_Getcwd
USE SystemInterface, ONLY: C_Chdir
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_INT) :: ierr
INTEGER :: ierr2
CHARACTER(:), ALLOCATABLE :: cwd

! Test 1: changes the working directory
ierr = C_Chdir("/"//C_NULL_CHAR)
CALL System_Getcwd(cwd, ierr2)
CALL OK(ierr .EQ. 0, "C_Chdir: returns zero")
CALL OK(cwd .EQ. "/", "C_Chdir: working directory")

! Test 2: a directory that does not exist
ierr = C_Chdir("/easifem_no_such_dir"//C_NULL_CHAR)
CALL OK(ierr .EQ. -1, "C_Chdir: no such directory")
END PROGRAM main

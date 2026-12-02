!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Closedir

PROGRAM main
USE ISO_C_BINDING, ONLY: C_PTR
USE SystemFile_Method, ONLY: System_Closedir
USE SystemFile_Method, ONLY: System_Opendir
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(C_PTR) :: dir
INTEGER :: ierr

! Test 1: closes the directory
CALL System_Opendir("/tmp", dir, ierr)
CALL System_Closedir(dir, ierr)
CALL OK(ierr .EQ. 0, "System_Closedir: ierr is zero")

! Test 2: without ierr, the program stops if there is an error
CALL System_Opendir("/tmp", dir, ierr)
CALL System_Closedir(dir)
CALL OK(.TRUE., "System_Closedir: without ierr")
END PROGRAM main

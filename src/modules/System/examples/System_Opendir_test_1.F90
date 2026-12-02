!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Opendir

PROGRAM main
USE ISO_C_BINDING, ONLY: C_ASSOCIATED
USE ISO_C_BINDING, ONLY: C_NULL_PTR
USE ISO_C_BINDING, ONLY: C_PTR
USE SystemFile_Method, ONLY: System_Closedir
USE SystemFile_Method, ONLY: System_Opendir
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(C_PTR) :: dir
INTEGER :: ierr

! Test 1: opens a directory; trailing spaces are ignored
dir = C_NULL_PTR
CALL System_Opendir("/tmp  ", dir, ierr)
CALL OK(ierr .EQ. 0, "System_Opendir: ierr is zero")
CALL OK(C_ASSOCIATED(dir), "System_Opendir: associated")
CALL System_Closedir(dir, ierr)

! Test 2: a directory that does not exist
CALL System_Opendir("/easifem_no_such_dir", dir, ierr)
CALL OK(ierr .EQ. -1, "System_Opendir: ierr is -1")
CALL OK(.NOT. C_ASSOCIATED(dir), "System_Opendir: not associated")
END PROGRAM main

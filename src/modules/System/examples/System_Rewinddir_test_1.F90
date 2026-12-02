!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Rewinddir

PROGRAM main
USE ISO_C_BINDING, ONLY: C_PTR
USE SystemFile_Method, ONLY: System_Closedir
USE SystemFile_Method, ONLY: System_Opendir
USE SystemFile_Method, ONLY: System_Readdir
USE SystemFile_Method, ONLY: System_Rewinddir
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(C_PTR) :: dir
CHARACTER(:), ALLOCATABLE :: first, filename
INTEGER :: ierr

CALL System_Opendir("/usr", dir, ierr)

! read all entries
CALL System_Readdir(dir, first, ierr)
DO
  CALL System_Readdir(dir, filename, ierr)
  IF (filename .EQ. "") EXIT
END DO

! Test 1: reading starts again at the first entry
CALL System_Rewinddir(dir)
CALL System_Readdir(dir, filename, ierr)
CALL OK(ierr .EQ. 0, "System_Rewinddir: ierr is zero")
CALL OK(filename .EQ. first, "System_Rewinddir: first entry")

CALL System_Closedir(dir, ierr)
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing System_Dir with a missing directory

PROGRAM main
USE SystemFile_Method, ONLY: System_Dir
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(:), ALLOCATABLE :: files(:)

! Test 1: a missing directory gives an empty list
files = System_Dir("/easifem_no_such_dir")
CALL OK(ALLOCATED(files), "System_Dir: allocated")
IF (ALLOCATED(files)) THEN
  CALL OK(SIZE(files) .EQ. 0, "System_Dir: missing directory")
END IF

END PROGRAM main

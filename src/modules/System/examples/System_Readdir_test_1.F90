!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Readdir

PROGRAM main
USE ISO_C_BINDING, ONLY: C_PTR
USE SystemFile_Method, ONLY: System_Closedir
USE SystemFile_Method, ONLY: System_Mkdir
USE SystemFile_Method, ONLY: System_Opendir
USE SystemFile_Method, ONLY: System_Readdir
USE SystemFile_Method, ONLY: System_Remove
USE SystemOptions, ONLY: RWX_U
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: dname = "/tmp/easifem_System_Readdir_test_1"
TYPE(C_PTR) :: dir
CHARACTER(:), ALLOCATABLE :: filename
INTEGER :: ierr, unitNo, n
LOGICAL :: hasFile

ierr = System_Mkdir(dname, RWX_U)
OPEN (newunit=unitNo, file=dname//"/a.txt", status="REPLACE")
CLOSE (unitNo)

! Test 1: reads all entries: a.txt, dot and dot-dot
! A blank name marks the end of the directory.
CALL System_Opendir(dname, dir, ierr)
n = 0
hasFile = .FALSE.
DO
  CALL System_Readdir(dir, filename, ierr)
  IF (filename .EQ. "") EXIT
  IF (filename .EQ. "a.txt") hasFile = .TRUE.
  n = n + 1
END DO
CALL OK(hasFile, "System_Readdir: a.txt")
CALL OK(n .EQ. 3, "System_Readdir: number of entries")

! Test 2: at the end, ierr is -1
CALL OK(ierr .EQ. -1, "System_Readdir: end of the directory")

CALL System_Closedir(dir, ierr)
ierr = System_Remove(dname//"/a.txt")
ierr = System_Remove(dname)
END PROGRAM main

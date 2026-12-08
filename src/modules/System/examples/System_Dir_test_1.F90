!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Dir

PROGRAM main
USE SystemFile_Method, ONLY: System_Chdir
USE SystemFile_Method, ONLY: System_Dir
USE SystemFile_Method, ONLY: System_Mkdir
USE SystemFile_Method, ONLY: System_Remove
USE SystemOptions, ONLY: RWX_U
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: dname = "/tmp/easifem_System_Dir_test_1"
CHARACTER(:), ALLOCATABLE :: files(:)
INTEGER :: ierr

ierr = System_Mkdir(dname, RWX_U)
CALL MakeFile(dname//"/a.txt")
CALL MakeFile(dname//"/bcd.txt")
CALL MakeFile(dname//"/c.f90")

! Test 1: files that match a pattern
files = System_Dir(dname, "*.txt")
CALL OK(SIZE(files) .EQ. 2, "System_Dir: number of files")
CALL OK(ANY(files .EQ. "a.txt") .AND. ANY(files .EQ. "bcd.txt"), &
        "System_Dir: files")

! Test 2: the result has the length of the longest name
CALL OK(LEN(files) .EQ. LEN("bcd.txt"), "System_Dir: length")

! Test 3: without a pattern, dot and dot-dot are returned too
files = System_Dir(dname)
CALL OK(SIZE(files) .EQ. 5, "System_Dir: all files")

! Test 4: without a directory, the working directory is read
CALL System_Chdir(dname)
files = System_Dir(pattern="?.f90")
CALL OK(SIZE(files) .EQ. 1, "System_Dir: working directory")

! Test 5: no match
files = System_Dir(dname, "*.easifem")
CALL OK(SIZE(files) .EQ. 0, "System_Dir: no match")

CALL System_Chdir("/")
ierr = System_Remove(dname//"/a.txt")
ierr = System_Remove(dname//"/bcd.txt")
ierr = System_Remove(dname//"/c.f90")
ierr = System_Remove(dname)

CONTAINS

SUBROUTINE MakeFile(fname)
  CHARACTER(*), INTENT(IN) :: fname
  INTEGER :: unitNo
  OPEN (newunit=unitNo, file=fname, status="REPLACE")
  CLOSE (unitNo)
END SUBROUTINE MakeFile

END PROGRAM main

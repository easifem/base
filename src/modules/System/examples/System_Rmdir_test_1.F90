!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Rmdir

PROGRAM main
USE SystemEnquiry_Method, ONLY: System_Isdir
USE SystemFile_Method, ONLY: System_Mkdir
USE SystemFile_Method, ONLY: System_Rmdir
USE SystemOptions, ONLY: RWX_U
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: dname = "/tmp/easifem_System_Rmdir_test_1"
INTEGER :: ierr

ierr = System_Mkdir(dname//"/sub", RWX_U)

! Test 1: a directory that is not empty
ierr = System_Rmdir(dname)
CALL OK(ierr .NE. 0 .AND. System_Isdir(dname), &
        "System_Rmdir: not empty")

! Test 2: an empty directory
ierr = System_Rmdir(dname//"/sub")
CALL OK(ierr .EQ. 0, "System_Rmdir: returns zero")
CALL OK(.NOT. System_Isdir(dname//"/sub"), &
        "System_Rmdir: directory is removed")
ierr = System_Rmdir(dname)

! Test 3: the result is ENOENT (2) if the directory does not exist
ierr = System_Rmdir(dname)
CALL OK(ierr .EQ. 2, "System_Rmdir: no such directory")
END PROGRAM main

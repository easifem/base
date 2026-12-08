!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Mkdir

PROGRAM main
USE SystemEnquiry_Method, ONLY: System_Isdir
USE SystemFile_Method, ONLY: System_Chdir
USE SystemFile_Method, ONLY: System_Mkdir
USE SystemFile_Method, ONLY: System_Rmdir
USE SystemOptions, ONLY: RWX_U
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: dname = "/tmp/easifem_System_Mkdir_test_1"
INTEGER :: ierr

ierr = System_Rmdir(dname//"/a/b")
ierr = System_Rmdir(dname//"/a")
ierr = System_Rmdir(dname//"/c")
ierr = System_Rmdir(dname)

! Test 1: creates the missing parent directories too
ierr = System_Mkdir(dname//"/a/b/", RWX_U)
CALL OK(ierr .EQ. 0, "System_Mkdir: returns zero")
CALL OK(System_Isdir(dname//"/a/b"), "System_Mkdir: parents are created")

! Test 2: a name without a slash
CALL System_Chdir(dname)
ierr = System_Mkdir("c", RWX_U)
CALL OK(ierr .EQ. 0 .AND. System_Isdir(dname//"/c"), &
        "System_Mkdir: relative name")

! Test 3: the directory already exists
ierr = System_Mkdir("c", RWX_U)
CALL OK(ierr .EQ. -1, "System_Mkdir: directory exists")

ierr = System_Rmdir(dname//"/a/b")
ierr = System_Rmdir(dname//"/a")
ierr = System_Rmdir(dname//"/c")
CALL System_Chdir("/")
ierr = System_Rmdir(dname)
END PROGRAM main

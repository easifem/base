!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Remove

PROGRAM main
USE SystemEnquiry_Method, ONLY: System_Isdir
USE SystemEnquiry_Method, ONLY: System_Isreg
USE SystemFile_Method, ONLY: System_Mkdir
USE SystemFile_Method, ONLY: System_Remove
USE SystemOptions, ONLY: RWX_U
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_System_Remove_test_1"
CHARACTER(*), PARAMETER :: dname = "/tmp/easifem_System_Remove_test_1_dir"
INTEGER :: ierr, unitNo

OPEN (newunit=unitNo, file=fname, status="REPLACE")
CLOSE (unitNo)

! Test 1: removes the file
ierr = System_Remove(fname)
CALL OK(ierr .EQ. 0, "System_Remove: returns zero")
CALL OK(.NOT. System_Isreg(fname), "System_Remove: file is removed")

! Test 2: the file does not exist any more
ierr = System_Remove(fname)
CALL OK(ierr .NE. 0, "System_Remove: no such file")

! Test 3: removes an empty directory
ierr = System_Mkdir(dname, RWX_U)
ierr = System_Remove(dname)
CALL OK(ierr .EQ. 0 .AND. .NOT. System_Isdir(dname), &
        "System_Remove: empty directory")
END PROGRAM main

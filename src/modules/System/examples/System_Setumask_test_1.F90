!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Setumask

PROGRAM main
USE GlobalData, ONLY: INT64
USE SystemFile_Method, ONLY: System_Mkdir
USE SystemFile_Method, ONLY: System_Rmdir
USE SystemFile_Method, ONLY: System_Setumask
USE SystemProcess_Method, ONLY: System_Getumask
USE SystemProcess_Method, ONLY: System_Stat
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: dname = "/tmp/easifem_System_Setumask_test_1"
INTEGER(INT64) :: values(13)
INTEGER :: oldMask, mask, ierr

! Test 1: returns the previous mask
oldMask = System_Setumask(INT(O'027'))
CALL OK(System_Getumask() .EQ. INT(O'027'), "System_Setumask: new mask")

! Test 2: the bits of the mask are cleared in a new directory
ierr = System_Rmdir(dname)
ierr = System_Mkdir(dname, INT(O'777'))
CALL System_Stat(dname, values)
CALL OK(IAND(values(3), INT(O'777', INT64)) .EQ. INT(O'750', INT64), &
        "System_Setumask: new directory")

mask = System_Setumask(oldMask)
CALL OK(mask .EQ. INT(O'027'), "System_Setumask: previous mask")

ierr = System_Rmdir(dname)
END PROGRAM main

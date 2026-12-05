!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: System_Stat sets values to 0 for a missing file

PROGRAM main
USE GlobalData, ONLY: INT64
USE SystemProcess_Method, ONLY: System_Stat
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "/tmp/easifem_System_Stat_test_2_none"
INTEGER(INT64) :: values(13)
INTEGER :: ierr

! Test 1: missing file with ierr
values = -7_INT64
CALL System_Stat(fname, values, ierr)
CALL OK(ierr .EQ. 1, "System_Stat: ierr is 1 for a missing file")
CALL OK(ALL(values .EQ. 0_INT64), "System_Stat: values are 0 (ierr)")

! Test 2: missing file without ierr
values = -7_INT64
CALL System_Stat(fname, values)
CALL OK(ALL(values .EQ. 0_INT64), "System_Stat: values are 0 (no ierr)")
END PROGRAM main

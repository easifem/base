!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Isblk

PROGRAM main
USE SystemEnquiry_Method, ONLY: System_Isblk
USE Test_Method, ONLY: OK
IMPLICIT NONE

LOGICAL :: ans(2)

! Test 1: /dev/null is a character device, not a block device
CALL OK(.NOT. System_Isblk("/dev/null"), "System_Isblk: /dev/null")

! Test 2: the function is elemental
ans = System_Isblk([CHARACTER(24) :: "/tmp", "/easifem_no_such_file"])
CALL OK(.NOT. ANY(ans), "System_Isblk: elemental")
END PROGRAM main

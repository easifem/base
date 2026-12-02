!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Ischr

PROGRAM main
USE SystemEnquiry_Method, ONLY: System_Ischr
USE Test_Method, ONLY: OK
IMPLICIT NONE

LOGICAL :: ans(3)

! Test 1: /dev/null is a character device
CALL OK(System_Ischr("/dev/null"), "System_Ischr: /dev/null")

! Test 2: the function is elemental
ans = System_Ischr([CHARACTER(24) :: "/dev/null", "/tmp", "/easifem_no"])
CALL OK(ALL(ans .EQV. [.TRUE., .FALSE., .FALSE.]), &
        "System_Ischr: elemental")
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Isdir

PROGRAM main
USE SystemEnquiry_Method, ONLY: System_Isdir
USE Test_Method, ONLY: OK
IMPLICIT NONE

LOGICAL :: ans(3)

! Test 1: a directory; trailing spaces are ignored
CALL OK(System_Isdir("/tmp   "), "System_Isdir: directory")

! Test 2: the function is elemental
ans = System_Isdir([CHARACTER(24) :: "/", "/dev/null", "/easifem_no"])
CALL OK(ALL(ans .EQV. [.TRUE., .FALSE., .FALSE.]), &
        "System_Isdir: elemental")
END PROGRAM main

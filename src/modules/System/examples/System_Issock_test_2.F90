!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: System_Issock is elemental
!
! Regression test for issue #1048: System_Issock was not ELEMENTAL,
! unlike the other System_Is* functions, so an array argument did not
! compile.

PROGRAM main
USE SystemEnquiry_Method, ONLY: System_Issock
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(len=32) :: paths(3)
LOGICAL :: res(3)

paths(1) = "/tmp"
paths(2) = "/easifem_no_such_file"
paths(3) = "."

! Test 1: an array of paths gives an array of results
res = System_Issock(paths)
CALL OK(.NOT. ANY(res), "System_Issock: array of paths")
END PROGRAM main

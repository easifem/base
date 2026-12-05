!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing System_Realpath in a loop (memory of realpath is freed)

! Run under valgrind (Linux) or leaks (macOS) to see that no memory leaks.

PROGRAM main
USE SystemFile_Method, ONLY: System_Realpath
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER, PARAMETER :: n = 10000
CHARACTER(:), ALLOCATABLE :: path
INTEGER :: i
LOGICAL :: isok

! Test 1: the result is right after the C buffer is freed, in every call
isok = .TRUE.
DO i = 1, n
  path = System_Realpath("/usr/./..")
  IF (path .NE. "/") isok = .FALSE.
END DO
CALL OK(isok, "System_Realpath: right result in a loop")

! Test 2: a failed call frees nothing and returns the null character
path = System_Realpath("/easifem_no_such_file")
CALL OK(path .EQ. CHAR(0), "System_Realpath: no such file")
END PROGRAM main

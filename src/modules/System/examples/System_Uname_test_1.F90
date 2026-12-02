!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Uname

PROGRAM main
USE SystemProcess_Method, ONLY: System_Uname
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1), PARAMETER :: which(5) = ["s", "r", "v", "n", "m"]
CHARACTER(256) :: nameOut
INTEGER :: ii

! Test 1: each selector gives a value; the rest is filled with blanks
DO ii = 1, SIZE(which)
  CALL System_Uname(which(ii), nameOut)
  CALL OK(LEN_TRIM(nameOut) .GT. 0 .AND. nameOut .NE. "UNKNOWN" .AND. &
          INDEX(nameOut, CHAR(0)) .EQ. 0, &
          "System_Uname: selector "//which(ii))
END DO
END PROGRAM main

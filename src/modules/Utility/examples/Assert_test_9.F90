!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Assert accepts an empty vector of integers

PROGRAM main
USE AssertUtility, ONLY: Assert
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: nn(0)

! Assert stops the program if the check fails
CALL Assert(nn, msg="empty vector", file=__FILE__, line=__LINE__, &
            routine="main")
CALL OK(.TRUE., "Assert(nn) empty vector")

END PROGRAM main

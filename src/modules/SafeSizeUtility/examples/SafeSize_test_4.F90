!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: SafeSize of a vector with more than 2**31 - 1 entries
!
! I4B can hold such a size only in a build with USE_Int64. In other
! builds the test checks nothing. The vector is never written, so on
! Linux it takes almost no physical memory.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE SafeSizeUtility, ONLY: SafeSize
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(INT8), ALLOCATABLE :: a(:)
INTEGER(INT64) :: n
INTEGER :: ierr
CHARACTER(256) :: msg

n = INT(HUGE(1_INT32), kind=INT64) + 10_INT64

IF (INT(HUGE(1_I4B), kind=INT64) .LT. n) THEN
  CALL OK(.TRUE., "skipped: I4B is 32-bit")
  STOP
END IF

ALLOCATE (a(n), stat=ierr, errmsg=msg)
IF (ierr .NE. 0) THEN
  CALL OK(.TRUE., "skipped: not enough memory")
  STOP
END IF

CALL OK(INT(SafeSize(a), kind=INT64) .EQ. n, "size above 2**31 - 1")

END PROGRAM main

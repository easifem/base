!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: System_Gethostname returns the full host name

PROGRAM main
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_NULL_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_SIZE_T
USE SystemInterface, ONLY: C_Gethostname
USE SystemProcess_Method, ONLY: System_Gethostname
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(:), ALLOCATABLE :: hostName
CHARACTER(len=1024, kind=C_CHAR) :: buf
INTEGER(C_INT) :: cerr
INTEGER :: ierr, n

! Reference name from a large buffer
buf = ""
cerr = C_Gethostname(buf, 1024_C_SIZE_T)
n = INDEX(buf, C_NULL_CHAR)

CALL System_Gethostname(hostName, ierr)

! Test 1: the call succeeds
CALL OK(ierr .EQ. 0, "System_Gethostname: ierr is zero")

! Test 2: the name is not cut
CALL OK(cerr .EQ. 0 .AND. n .GT. 1, "C_Gethostname: reference name")
CALL OK(hostName .EQ. buf(1:MAX(n, 1) - 1), &
        "System_Gethostname: same as C_Gethostname")
END PROGRAM main

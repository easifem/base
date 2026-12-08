!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Gethostname

PROGRAM main
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_NULL_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_SIZE_T
USE SystemInterface, ONLY: C_Gethostname
USE SystemProcess_Method, ONLY: System_Uname
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(len=256, kind=C_CHAR) :: buf
CHARACTER(len=256) :: nodeName
INTEGER(C_INT) :: ierr
INTEGER :: n

! Test 1: the name ends with the null character
buf = ""
ierr = C_Gethostname(buf, 256_C_SIZE_T)
n = INDEX(buf, C_NULL_CHAR)
CALL OK(ierr .EQ. 0, "C_Gethostname: returns zero")
CALL OK(n .GT. 1, "C_Gethostname: null character")

! Test 2: same name as System_Uname
CALL System_Uname("n", nodeName)
CALL OK(buf(1:MAX(n, 1) - 1) .EQ. TRIM(nodeName), &
        "C_Gethostname: same as System_Uname")
END PROGRAM main

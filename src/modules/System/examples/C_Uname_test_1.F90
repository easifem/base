!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Uname

PROGRAM main
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_INT
USE SystemInterface, ONLY: C_Uname
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(len=256, kind=C_CHAR) :: buf

! Test 1: the kernel name; the rest of the buffer is blank
buf = ""
CALL C_Uname("s", buf, INT(LEN(buf), C_INT))
CALL OK(LEN_TRIM(buf) .GT. 0 .AND. LEN_TRIM(buf) .LT. LEN(buf), &
        "C_Uname: kernel name")

! Test 2: the hardware name
buf = ""
CALL C_Uname("m", buf, INT(LEN(buf), C_INT))
CALL OK(LEN_TRIM(buf) .GT. 0 .AND. LEN_TRIM(buf) .LT. LEN(buf), &
        "C_Uname: hardware name")
END PROGRAM main

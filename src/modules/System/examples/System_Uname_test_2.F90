!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: System_Uname with a NAMEOUT shorter than the result

PROGRAM main
USE SystemProcess_Method, ONLY: System_Uname
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(256) :: fullName
CHARACTER(64) :: buf

CALL System_Uname("s", fullName)

! Test 1: a short NAMEOUT gets the first characters only
buf = REPEAT("X", LEN(buf))
CALL System_Uname("s", buf(1:2))
CALL OK(buf(1:2) .EQ. fullName(1:2), "System_Uname: first two chars")
CALL OK(buf(3:) .EQ. REPEAT("X", LEN(buf) - 2), &
        "System_Uname: memory after NAMEOUT unchanged")

! Test 2: an unknown selector with a short NAMEOUT
buf = REPEAT("X", LEN(buf))
CALL System_Uname("q", buf(1:2))
CALL OK(buf(1:2) .EQ. "UN", "System_Uname: unknown selector")
CALL OK(buf(3:) .EQ. REPEAT("X", LEN(buf) - 2), &
        "System_Uname: unknown selector, memory unchanged")

! Test 3: a long NAMEOUT is padded with blanks and has no null
buf = REPEAT("X", LEN(buf))
CALL System_Uname("s", buf)
CALL OK(buf .EQ. fullName(1:LEN(buf)), "System_Uname: blank padding")
CALL OK(INDEX(buf, CHAR(0)) .EQ. 0, "System_Uname: no null character")
END PROGRAM main

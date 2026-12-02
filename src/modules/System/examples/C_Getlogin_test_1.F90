!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_Getlogin

PROGRAM main
USE ISO_C_BINDING, ONLY: C_ASSOCIATED
USE ISO_C_BINDING, ONLY: C_PTR
USE System_Utility, ONLY: C2F_String
USE SystemInterface, ONLY: C_Getlogin
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(C_PTR) :: cptr
LOGICAL :: isok

! Test 1: the login name is not empty.
! The pointer is null if there is no login name, e.g. in a container.
cptr = C_Getlogin()
isok = .TRUE.
IF (C_ASSOCIATED(cptr)) isok = LEN(C2F_String(cptr)) .GT. 0
CALL OK(isok, "C_Getlogin: login name or null pointer")
END PROGRAM main

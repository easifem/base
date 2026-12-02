!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Umask

PROGRAM main
USE ISO_C_BINDING, ONLY: C_INT
USE SystemInterface, ONLY: System_Umask
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(C_INT) :: oldMask, mask

! Test 1: each call returns the mask set by the previous call
oldMask = System_Umask(INT(O'022', C_INT))
mask = System_Umask(INT(O'077', C_INT))
CALL OK(mask .EQ. INT(O'022', C_INT), "System_Umask: first mask")

mask = System_Umask(oldMask)
CALL OK(mask .EQ. INT(O'077', C_INT), "System_Umask: second mask")

! Test 2: only the permission bits are used
mask = System_Umask(INT(O'7777', C_INT))
mask = System_Umask(oldMask)
CALL OK(mask .EQ. INT(O'777', C_INT), "System_Umask: permission bits")
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing System_Getumask

PROGRAM main
USE SystemFile_Method, ONLY: System_Setumask
USE SystemProcess_Method, ONLY: System_Getumask
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER :: oldMask, mask

! Test 1: returns the mask set before
oldMask = System_Setumask(INT(O'027'))
CALL OK(System_Getumask() .EQ. INT(O'027'), "System_Getumask: mask")

! Test 2: the mask is not changed
CALL OK(System_Getumask() .EQ. INT(O'027'), "System_Getumask: same mask")

mask = System_Setumask(oldMask)
END PROGRAM main

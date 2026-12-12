!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Reverse is available from the module Utility

PROGRAM main
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE Utility, ONLY: Reverse
IMPLICIT NONE

INTEGER(I4B) :: a(4)

a = [1_I4B, 2_I4B, 3_I4B, 4_I4B]
CALL Reverse(a, 1_I4B, 3_I4B)
CALL OK(ALL(a .EQ. [3_I4B, 2_I4B, 1_I4B, 4_I4B]), "Reverse from Utility")

END PROGRAM main

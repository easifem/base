!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Partition splits equal entries between both parts
!
! Description:
!   All entries equal to the pivot went to the left part, so a constant
!   vector gave parts with SIZE - 1 and 0 entries.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PartitionUtility, ONLY: Partition
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: a(8), b(9), ip
REAL(DFP) :: r(101)

! constant vector
a = 3_I4B
CALL Partition(a, 1_I4B, 8_I4B, ip)
CALL OK(ip .EQ. 5_I4B, "constant: balanced split")
CALL OK(ALL(a .EQ. 3_I4B), "constant: values kept")

r = 0.5_DFP
CALL Partition(r, 1_I4B, 101_I4B, ip)
CALL OK(ip .GT. 40_I4B .AND. ip .LT. 60_I4B, "constant real: balanced split")

! the pivot value 4 occurs several times
b = [4_I4B, 9_I4B, 4_I4B, 1_I4B, 4_I4B, 4_I4B, 7_I4B, 2_I4B, 4_I4B]
CALL Partition(b, 1_I4B, 9_I4B, ip)
CALL OK(b(ip) .EQ. 4_I4B, "pivot value")
CALL OK(ALL(b(1:ip - 1) .LE. 4_I4B), "left part <= pivot")
CALL OK(ALL(b(ip + 1:9) .GE. 4_I4B), "right part >= pivot")
CALL OK(COUNT(b .EQ. 4_I4B) .EQ. 5 .AND. SUM(b) .EQ. 39_I4B, "values kept")

! two entries
a(1:2) = [2_I4B, 1_I4B]
CALL Partition(a, 1_I4B, 2_I4B, ip)
CALL OK(ip .EQ. 2_I4B .AND. ALL(a(1:2) .EQ. [1_I4B, 2_I4B]), "two entries")

END PROGRAM main

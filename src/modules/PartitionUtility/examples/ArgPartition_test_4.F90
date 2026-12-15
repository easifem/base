!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: ArgPartition splits equal entries between both parts
!
! Description:
!   All entries equal to the pivot went to the left part, so a constant
!   vector gave parts with SIZE - 1 and 0 entries.

PROGRAM main
USE GlobalData, ONLY: I4B
USE PartitionUtility, ONLY: ArgPartition
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: a(8), idx(8), b(9), idxb(9), ip, ii

! constant vector
a = 3_I4B
idx = [(ii, ii=1, 8)]
CALL ArgPartition(a, idx, 1_I4B, 8_I4B, ip)
CALL OK(ip .EQ. 5_I4B, "constant: balanced split")
CALL OK(ALL([(COUNT(idx .EQ. ii) .EQ. 1, ii=1, 8)]), &
        "constant: idx is a permutation")

! the pivot value 4 occurs several times
b = [4_I4B, 9_I4B, 4_I4B, 1_I4B, 4_I4B, 4_I4B, 7_I4B, 2_I4B, 4_I4B]
idxb = [(ii, ii=1, 9)]
CALL ArgPartition(b, idxb, 1_I4B, 9_I4B, ip)
CALL OK(b(idxb(ip)) .EQ. 4_I4B, "pivot value")
CALL OK(ALL(b(idxb(1:ip - 1)) .LE. 4_I4B), "left part <= pivot")
CALL OK(ALL(b(idxb(ip + 1:9)) .GE. 4_I4B), "right part >= pivot")
CALL OK(ALL([(COUNT(idxb .EQ. ii) .EQ. 1, ii=1, 9)]), &
        "idx is a permutation")

END PROGRAM main

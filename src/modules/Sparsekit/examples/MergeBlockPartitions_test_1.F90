!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Merge a row partition and a column partition

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: MergeBlockPartitions
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: kvstr(3), kvstc(3), kvst(4), n

! The matrix has 5 rows and 5 columns
kvstr = [1, 3, 6]

! Test 1: the block columns start at 1 and 4
kvstc = [1, 4, 6]
CALL MergeBlockPartitions(2, kvstr, 2, kvstc, n, kvst)
CALL OK(n .EQ. 3, "number of blocks")
CALL OK(ALL(kvst .EQ. [1, 3, 4, 6]), &
        "start of each block")

! Test 2: both partitions are the same
kvstc = kvstr
CALL MergeBlockPartitions(2, kvstr, 2, kvstc, n, kvst)
CALL OK(n .EQ. 2, "equal partitions: number of blocks")
CALL OK(ALL(kvst(1:3) .EQ. [1, 3, 6]), &
        "equal partitions: start of each block")

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing that OMP_Partition balances the work of the threads
!
! The lengths of the parts differ by at most one. The parts of all ranks
! together cover 1 to N, each index one time.

PROGRAM main
USE BaseType, ONLY: OMP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OpenMP_Method, ONLY: OMP_Finalize
USE OpenMP_Method, ONLY: OMP_Partition
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the first ranks take one more index than the last one
BLOCK
  OMP%RANK = 6
  CALL OK(ALL(OMP_Partition(15_I4B, 8_I4B) .EQ. [13, 14, 1, 2]), &
          "OMP_Partition: N=15, 8 threads, rank 6")
  OMP%RANK = 7
  CALL OK(ALL(OMP_Partition(15_I4B, 8_I4B) .EQ. [15, 15, 1, 1]), &
          "OMP_Partition: N=15, 8 threads, rank 7")
END BLOCK

! Test 2: balanced parts that follow each other, for many N
BLOCK
  INTEGER(I4B), PARAMETER :: nt = 8
  INTEGER(I4B) :: part(4), rank, n, last, minSize, maxSize
  LOGICAL(LGT) :: balanced, covered
  balanced = .TRUE.
  covered = .TRUE.
  DO n = 0, 40
    last = 0
    minSize = n
    maxSize = 0
    DO rank = 0, nt - 1
      OMP%RANK = rank
      part = OMP_Partition(n, nt)
      covered = covered .AND. (part(1) .EQ. last + 1) .AND. &
                (part(2) - part(1) + 1 .EQ. part(4))
      last = part(2)
      minSize = MIN(minSize, part(4))
      maxSize = MAX(maxSize, part(4))
    END DO
    covered = covered .AND. (last .EQ. n)
    balanced = balanced .AND. (maxSize - minSize .LE. 1)
  END DO
  CALL OK(balanced, "OMP_Partition: lengths differ by at most one")
  CALL OK(covered, "OMP_Partition: the parts cover 1 to N")
END BLOCK

CALL OMP_Finalize()
END PROGRAM main

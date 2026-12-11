!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing OMP_Partition for each rank, with N >= number of threads
!
! `OMP_Partition` reads the rank of the calling thread from `OMP%RANK`.
! The test sets this rank, so that it can check all parts on one thread.

PROGRAM main
USE BaseType, ONLY: OMP
USE GlobalData, ONLY: I4B
USE OpenMP_Method, ONLY: OMP_Finalize
USE OpenMP_Method, ONLY: OMP_Partition
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: N is a multiple of the number of threads
BLOCK
  OMP%RANK = 0
  CALL OK(ALL(OMP_Partition(8_I4B, 2_I4B) .EQ. [1, 4, 1, 4]), &
          "OMP_Partition: N=8, 2 threads, rank 0")
  OMP%RANK = 1
  CALL OK(ALL(OMP_Partition(8_I4B, 2_I4B) .EQ. [5, 8, 1, 4]), &
          "OMP_Partition: N=8, 2 threads, rank 1")
END BLOCK

! Test 2: the first ranks share the remainder
BLOCK
  OMP%RANK = 0
  CALL OK(ALL(OMP_Partition(10_I4B, 4_I4B) .EQ. [1, 3, 1, 3]), &
          "OMP_Partition: N=10, 4 threads, rank 0")
  OMP%RANK = 1
  CALL OK(ALL(OMP_Partition(10_I4B, 4_I4B) .EQ. [4, 6, 1, 3]), &
          "OMP_Partition: N=10, 4 threads, rank 1")
  OMP%RANK = 2
  CALL OK(ALL(OMP_Partition(10_I4B, 4_I4B) .EQ. [7, 8, 1, 2]), &
          "OMP_Partition: N=10, 4 threads, rank 2")
  OMP%RANK = 3
  CALL OK(ALL(OMP_Partition(10_I4B, 4_I4B) .EQ. [9, 10, 1, 2]), &
          "OMP_Partition: N=10, 4 threads, rank 3")
END BLOCK

! Test 3: one thread takes the whole vector
BLOCK
  OMP%RANK = 0
  CALL OK(ALL(OMP_Partition(5_I4B, 1_I4B) .EQ. [1, 5, 1, 5]), &
          "OMP_Partition: one thread")
END BLOCK

! Test 4: one entry for each thread
BLOCK
  INTEGER(I4B) :: rank
  LOGICAL :: isok
  isok = .TRUE.
  DO rank = 0, 3
    OMP%RANK = rank
    isok = isok .AND. ALL(OMP_Partition(4_I4B, 4_I4B) .EQ. &
                          [rank + 1, rank + 1, 1, 1])
  END DO
  CALL OK(isok, "OMP_Partition: N equal to the number of threads")
END BLOCK

! Test 5: the parts of all ranks cover 1 to N, each index one time
BLOCK
  INTEGER(I4B), PARAMETER :: n = 23, nt = 5
  INTEGER(I4B) :: rank, part(4), ii, hits(n), tsize
  hits = 0
  tsize = 0
  DO rank = 0, nt - 1
    OMP%RANK = rank
    part = OMP_Partition(n, nt)
    tsize = tsize + part(4)
    DO ii = part(1), part(2), part(3)
      hits(ii) = hits(ii) + 1
    END DO
  END DO
  CALL OK(ALL(hits .EQ. 1), "OMP_Partition: each index is used once")
  CALL OK(tsize .EQ. n, "OMP_Partition: the lengths sum to N")
END BLOCK

CALL OMP_Finalize()
END PROGRAM main

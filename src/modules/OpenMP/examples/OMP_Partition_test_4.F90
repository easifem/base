!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing that OMP_Partition gives an empty loop to idle threads
!
! With more threads than indices, only rank 0 has work to do. The loop of
! every other rank must run zero times, so no entry is used twice and
! entry 0 is never used.

PROGRAM main
USE BaseType, ONLY: OMP
USE GlobalData, ONLY: I4B
USE OpenMP_Method, ONLY: OMP_Finalize
USE OpenMP_Method, ONLY: OMP_Partition
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: an idle thread gets an empty range
BLOCK
  OMP%RANK = 1
  CALL OK(ALL(OMP_Partition(3_I4B, 8_I4B) .EQ. [1, 0, 1, 0]), &
          "OMP_Partition: N=3, 8 threads, empty range on rank 1")
END BLOCK

! Test 2: the loops of all ranks together use each index once
BLOCK
  INTEGER(I4B), PARAMETER :: n = 3, nt = 8
  INTEGER(I4B) :: part(4), hits(0:n), rank, ii
  hits = 0
  DO rank = 0, nt - 1
    OMP%RANK = rank
    part = OMP_Partition(n, nt)
    DO ii = part(1), part(2), part(3)
      hits(ii) = hits(ii) + 1
    END DO
  END DO
  CALL OK(hits(0) .EQ. 0, "OMP_Partition: index 0 is never used")
  CALL OK(ALL(hits(1:n) .EQ. 1), "OMP_Partition: each index is used once")
END BLOCK

! Test 3: no rank loops when N is zero
BLOCK
  INTEGER(I4B), PARAMETER :: nt = 4
  INTEGER(I4B) :: part(4), rank, ii, cnt
  cnt = 0
  DO rank = 0, nt - 1
    OMP%RANK = rank
    part = OMP_Partition(0_I4B, nt)
    DO ii = part(1), part(2), part(3)
      cnt = cnt + 1
    END DO
  END DO
  CALL OK(cnt .EQ. 0, "OMP_Partition: N=0, empty loop on every rank")
END BLOCK

CALL OMP_Finalize()
END PROGRAM main

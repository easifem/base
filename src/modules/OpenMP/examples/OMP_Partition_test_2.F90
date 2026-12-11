!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing OMP_Partition when N is less than the number of threads
!
! The first N ranks take one entry each. The other ranks have nothing to
! do, so their loop from `part(1)` to `part(2)` must run zero times.

PROGRAM main
USE BaseType, ONLY: OMP
USE GlobalData, ONLY: I4B
USE OpenMP_Method, ONLY: OMP_Finalize
USE OpenMP_Method, ONLY: OMP_Partition
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: ranks 0 to 2 take one entry each
BLOCK
  INTEGER(I4B) :: rank, part(4)
  LOGICAL :: isok
  isok = .TRUE.
  DO rank = 0, 2
    OMP%RANK = rank
    part = OMP_Partition(3_I4B, 8_I4B)
    isok = isok .AND. ALL(part .EQ. [rank + 1, rank + 1, 1, 1])
  END DO
  CALL OK(isok, "OMP_Partition: N=3, 8 threads, one entry on ranks 0 to 2")
END BLOCK

! Test 2: the length is zero on the other ranks
BLOCK
  INTEGER(I4B) :: rank, part(4)
  LOGICAL :: isok
  isok = .TRUE.
  DO rank = 3, 7
    OMP%RANK = rank
    part = OMP_Partition(3_I4B, 8_I4B)
    isok = isok .AND. (part(4) .EQ. 0)
  END DO
  CALL OK(isok, "OMP_Partition: N=3, 8 threads, length 0 on other ranks")
END BLOCK

! Test 3: the loop of the other ranks runs zero times
BLOCK
  INTEGER(I4B) :: part(4), ii, cnt
  OMP%RANK = 3
  part = OMP_Partition(3_I4B, 8_I4B)
  cnt = 0
  DO ii = part(1), part(2), part(3)
    cnt = cnt + 1
  END DO
  CALL OK(cnt .EQ. part(4), &
          "OMP_Partition: N=3, 8 threads, empty loop on rank 3")
END BLOCK

! Test 4: an empty vector, rank 0
BLOCK
  INTEGER(I4B) :: part(4), ii, cnt
  OMP%RANK = 0
  part = OMP_Partition(0_I4B, 2_I4B)
  cnt = 0
  DO ii = part(1), part(2), part(3)
    cnt = cnt + 1
  END DO
  CALL OK((cnt .EQ. 0) .AND. (part(4) .EQ. 0), &
          "OMP_Partition: N=0, empty loop on rank 0")
END BLOCK

! Test 5: an empty vector, rank 1
BLOCK
  INTEGER(I4B) :: part(4), ii, cnt
  OMP%RANK = 1
  part = OMP_Partition(0_I4B, 2_I4B)
  cnt = 0
  DO ii = part(1), part(2), part(3)
    cnt = cnt + 1
  END DO
  CALL OK((cnt .EQ. 0) .AND. (part(4) .EQ. 0), &
          "OMP_Partition: N=0, empty loop on rank 1")
END BLOCK

CALL OMP_Finalize()
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing OMP_Partition inside a parallel region
!
! Each thread calls `OMP_Initiate` first, then works on its own part of
! the vector.

PROGRAM main
USE BaseType, ONLY: OMP
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OpenMP_Method, ONLY: OMP_Finalize
USE OpenMP_Method, ONLY: OMP_Initiate
USE OpenMP_Method, ONLY: OMP_Partition
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 10000
INTEGER(I4B) :: hits(n), part(4), ii
REAL(DFP) :: total, mytotal

! Test 1: each entry is visited once
hits = 0
!$OMP PARALLEL DEFAULT(SHARED) PRIVATE(part, ii)
CALL OMP_Initiate()
part = OMP_Partition(n, OMP%NUM_THREADS)
DO ii = part(1), part(2), part(3)
  !$OMP ATOMIC
  hits(ii) = hits(ii) + 1
END DO
CALL OMP_Finalize()
!$OMP END PARALLEL
CALL OK(ALL(hits .EQ. 1), "OMP_Partition: parallel, each index once")

! Test 2: sum of 1 to n
total = 0.0_DFP
!$OMP PARALLEL DEFAULT(SHARED) PRIVATE(part, ii, mytotal)
CALL OMP_Initiate()
part = OMP_Partition(n, OMP%NUM_THREADS)
mytotal = 0.0_DFP
DO ii = part(1), part(2), part(3)
  mytotal = mytotal + REAL(ii, DFP)
END DO
!$OMP CRITICAL
total = total + mytotal
!$OMP END CRITICAL
CALL OMP_Finalize()
!$OMP END PARALLEL
CALL OK(ABS(total - 50005000.0_DFP) .LT. 1.0E-3_DFP, &
        "OMP_Partition: parallel, sum of 1 to n")

END PROGRAM main

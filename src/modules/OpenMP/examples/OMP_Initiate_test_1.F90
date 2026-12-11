!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing OMP_Initiate outside and inside a parallel region
!
! `OMP` is private to each thread. Each thread therefore calls
! `OMP_Initiate` inside the parallel region.

PROGRAM main
USE BaseType, ONLY: OMP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: OMP_THREADS_JOINED
USE OpenMP_Method, ONLY: OMP_Finalize
USE OpenMP_Method, ONLY: OMP_Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: OMP_Initiate outside a parallel region sees one thread
BLOCK
  CALL OMP_Initiate()
  CALL OK(OMP%IS_INIT, "OMP_Initiate: serial, IS_INIT is true")
  CALL OK(OMP%DID_I_INIT, "OMP_Initiate: serial, DID_I_INIT is true")
  CALL OK(OMP%STATE .EQ. OMP_THREADS_JOINED, &
          "OMP_Initiate: serial, STATE is joined")
  CALL OK(OMP%RANK .EQ. 0, "OMP_Initiate: serial, RANK is 0")
  CALL OK(OMP%NUM_THREADS .EQ. 1, &
          "OMP_Initiate: serial, NUM_THREADS is 1")
  CALL OK(OMP%MAX_THREADS .GE. 1, &
          "OMP_Initiate: serial, MAX_THREADS is at least 1")
  CALL OMP_Finalize()
END BLOCK

! Test 2: OMP_Initiate inside a parallel region.
! The sum of the ranks is 0 + 1 + ... + (nt - 1).
BLOCK
  INTEGER(I4B) :: nt, totalRank, totalCall
  LOGICAL(LGT) :: isok

  nt = 0
  totalRank = 0
  totalCall = 0
  isok = .TRUE.

  !$OMP PARALLEL DEFAULT(SHARED)
  CALL OMP_Initiate()
  !$OMP CRITICAL
  totalRank = totalRank + OMP%RANK
  totalCall = totalCall + 1
  nt = OMP%NUM_THREADS
  isok = isok .AND. OMP%IS_INIT .AND. &
         (OMP%RANK .LT. OMP%NUM_THREADS) .AND. &
         (OMP%NUM_THREADS .LE. OMP%MAX_THREADS)
  !$OMP END CRITICAL
  CALL OMP_Finalize()
  !$OMP END PARALLEL

  CALL OK(isok, "OMP_Initiate: parallel, RANK < NUM_THREADS")
  CALL OK(totalCall .EQ. nt, &
          "OMP_Initiate: parallel, one object for each thread")
  CALL OK(totalRank .EQ. nt * (nt - 1) / 2, &
          "OMP_Initiate: parallel, all ranks are different")
END BLOCK

END PROGRAM main

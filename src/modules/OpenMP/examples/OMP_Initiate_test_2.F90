!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing the thread state that OMP_Initiate sets
!
! The state is joined in serial code and forked in a parallel region
! with more than one thread.

PROGRAM main
USE BaseType, ONLY: OMP
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: OMP_THREADS_FORKED
USE GlobalData, ONLY: OMP_THREADS_JOINED
USE OpenMP_Method, ONLY: OMP_Finalize
USE OpenMP_Method, ONLY: OMP_Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the state is joined in serial code
BLOCK
  CALL OMP_Initiate()
  CALL OK(OMP%STATE .EQ. OMP_THREADS_JOINED, &
          "OMP_Initiate: serial, STATE is joined")
  CALL OMP_Finalize()
END BLOCK

! Test 2: old values of the counts and the rank are replaced
BLOCK
  OMP%RANK = 3
  OMP%NUM_THREADS = 4
  CALL OMP_Initiate()
  CALL OK(OMP%RANK .EQ. 0, "OMP_Initiate: serial, RANK is reset")
  CALL OK(OMP%NUM_THREADS .EQ. 1, &
          "OMP_Initiate: serial, NUM_THREADS is reset")
  CALL OMP_Finalize()
END BLOCK

! Test 3: the state is forked if the parallel region has many threads
BLOCK
  LOGICAL(LGT) :: isok
  isok = .TRUE.
  !$OMP PARALLEL DEFAULT(SHARED) NUM_THREADS(2)
  CALL OMP_Initiate()
  !$OMP CRITICAL
  isok = isok .AND. ((OMP%STATE .EQ. OMP_THREADS_FORKED) .EQV. &
                     (OMP%NUM_THREADS .GT. 1))
  !$OMP END CRITICAL
  CALL OMP_Finalize()
  !$OMP END PARALLEL
  CALL OK(isok, "OMP_Initiate: parallel, STATE is forked")
END BLOCK

END PROGRAM main

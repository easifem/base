!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing that OMP_Finalize resets the OMP object

PROGRAM main
USE BaseType, ONLY: OMP
USE BaseType, ONLY: TypeOpenMP
USE GlobalData, ONLY: OMP_THREADS_JOINED
USE OpenMP_Method, ONLY: OMP_Finalize
USE OpenMP_Method, ONLY: OMP_Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: OMP_Finalize after OMP_Initiate
BLOCK
  CALL OMP_Initiate()
  CALL OMP_Finalize()
  CALL OK(.NOT. OMP%IS_INIT, "OMP_Finalize: IS_INIT is false")
  CALL OK(.NOT. OMP%DID_I_INIT, "OMP_Finalize: DID_I_INIT is false")
  CALL OK(OMP%STATE .EQ. OMP_THREADS_JOINED, &
          "OMP_Finalize: STATE is joined")
  CALL OK(OMP%RANK .EQ. 0, "OMP_Finalize: RANK is 0")
  CALL OK(OMP%NUM_THREADS .EQ. 1, "OMP_Finalize: NUM_THREADS is 1")
  CALL OK(OMP%MAX_THREADS .EQ. 1, "OMP_Finalize: MAX_THREADS is 1")
END BLOCK

! Test 2: the object has its default values again
BLOCK
  OMP%RANK = 3
  OMP%NUM_THREADS = 4
  OMP%MAX_THREADS = 8
  CALL OMP_Finalize()
  CALL OK(ALL([OMP%RANK, OMP%NUM_THREADS, OMP%MAX_THREADS, OMP%STATE] &
              .EQ. [TypeOpenMP%RANK, TypeOpenMP%NUM_THREADS, &
                    TypeOpenMP%MAX_THREADS, TypeOpenMP%STATE]), &
          "OMP_Finalize: integer components have the default values")
END BLOCK

! Test 3: a second call changes nothing
BLOCK
  CALL OMP_Finalize()
  CALL OMP_Finalize()
  CALL OK((OMP%STATE .EQ. OMP_THREADS_JOINED) .AND. &
          (.NOT. OMP%IS_INIT), "OMP_Finalize: a second call is safe")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing Initiate (obj_Initiate1) sets mapRow and valMapSize
!
! Two variables: "U" with 3 space and 1 time component (3 dofs), and
! "P", a scalar with 2 time components (2 dofs). So there are 5 dofs,
! mapRow is 3 and valMapSize is 6. Deallocate sets both back to 0.

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: FMT_NODES
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj

CALL Initiate(obj=obj, tNodes=[10, 4], names=["U", "P"], &
              spacecompo=[3, -1], timecompo=[1, 2], storagefmt=FMT_NODES)

! Test 1: sizes after Initiate
CALL OK(obj%mapRow .EQ. 3, "Initiate: mapRow")
CALL OK(obj%mapRow .EQ. SIZE(obj%map, 1), "Initiate: mapRow is rows of map")
CALL OK(obj%valMapSize .EQ. 6, "Initiate: valMapSize")
CALL OK(obj%valMapSize .EQ. SIZE(obj%valMap), &
        "Initiate: valMapSize is size of valMap")

! Test 2: Deallocate resets the sizes
CALL DEALLOCATE (obj)
CALL OK(obj%mapRow .EQ. 0, "Deallocate: mapRow")
CALL OK(obj%valMapSize .EQ. 0, "Deallocate: valMapSize")

END PROGRAM main

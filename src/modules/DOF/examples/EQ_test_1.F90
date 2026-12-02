!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing .EQ. and .NE. of DOF_

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE DOF_Method, ONLY: OPERATOR(.EQ.)
USE DOF_Method, ONLY: OPERATOR(.NE.)
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj1, obj2

CALL Initiate(obj=obj1, tNodes=[3_I4B, 3_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[2_I4B, 1_I4B], &
              storageFMT=FMT_NODES)

! Test 1: two objects with the same data are equal
CALL Initiate(obj=obj2, tNodes=[3_I4B, 3_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[2_I4B, 1_I4B], &
              storageFMT=FMT_NODES)
CALL OK(obj1 .EQ. obj2, "EQ: same data")
CALL OK(.NOT. (obj1 .NE. obj2), "NE: same data")

! Test 2: a different storage format makes them different
CALL Initiate(obj=obj2, tNodes=[3_I4B, 3_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[2_I4B, 1_I4B], &
              storageFMT=FMT_DOF)
CALL OK(.NOT. (obj1 .EQ. obj2), "EQ: different storageFMT")
CALL OK(obj1 .NE. obj2, "NE: different storageFMT")

! Test 3: a different number of nodes makes them different
CALL Initiate(obj=obj2, tNodes=[3_I4B, 2_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[2_I4B, 1_I4B], &
              storageFMT=FMT_NODES)
CALL OK(.NOT. (obj1 .EQ. obj2), "EQ: different tNodes")
CALL OK(obj1 .NE. obj2, "NE: different tNodes")

CALL DEALLOCATE (obj1)
CALL DEALLOCATE (obj2)
END PROGRAM main

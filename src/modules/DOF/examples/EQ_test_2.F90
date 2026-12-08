!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing .EQ. and .NE. of DOF_ objects of different size

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE DOF_Method, ONLY: OPERATOR(.EQ.)
USE DOF_Method, ONLY: OPERATOR(.NE.)
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: a, b, c, d

CALL Initiate(obj=a, tNodes=[3_I4B], names=["P"], spacecompo=[-1_I4B], &
              timecompo=[1_I4B], storageFMT=FMT_NODES)
CALL Initiate(obj=b, tNodes=[3_I4B, 3_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[1_I4B, 1_I4B], &
              storageFMT=FMT_NODES)

! Test 1: a different number of variables makes them different
CALL OK(.NOT. (a .EQ. b), "EQ: different number of variables")
CALL OK(a .NE. b, "NE: different number of variables")

! Test 2: an object that is not initiated differs from an initiated one
c%storageFMT = a%storageFMT
CALL OK(.NOT. (a .EQ. c), "EQ: initiated and not initiated")
CALL OK(.NOT. (c .EQ. a), "EQ: not initiated and initiated")
CALL OK(a .NE. c, "NE: initiated and not initiated")

! Test 3: two objects that are not initiated are equal
d%storageFMT = c%storageFMT
CALL OK(c .EQ. d, "EQ: both not initiated")

CALL DEALLOCATE (a)
CALL DEALLOCATE (b)
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing .DOFStartIndex. and .DOFEndIndex. of DOF_

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE DOF_Method, ONLY: OPERATOR(.DOFEndIndex.)
USE DOF_Method, ONLY: OPERATOR(.DOFStartIndex.)
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj

! V: 2 space and 2 time components (4 dofs), P: scalar (1 dof)
CALL Initiate(obj=obj, tNodes=[3_I4B, 3_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[2_I4B, 1_I4B], &
              storageFMT=FMT_NODES)

! Test 1: first dof of each physical variable
CALL OK((obj.DOFStartIndex.1_I4B) .EQ. 1, "DOFStartIndex: V")
CALL OK((obj.DOFStartIndex.2_I4B) .EQ. 5, "DOFStartIndex: P")

! Test 2: last dof of each physical variable
CALL OK((obj.DOFEndIndex.1_I4B) .EQ. 4, "DOFEndIndex: V")
CALL OK((obj.DOFEndIndex.2_I4B) .EQ. 5, "DOFEndIndex: P")

CALL DEALLOCATE (obj)
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing Set for one space and one time component
!
! One physical variable `U` with 2 space components, 2 time components
! and 2 nodes. The dof of (space s, time t) is `s + (t - 1) * 2`, so
! there are 4 dofs and `vec` has 8 entries.
!
! - DOF_FMT: entry of (node n, dof d) is `(d - 1) * 2 + n`
! - NODES_FMT: entry of (node n, dof d) is `(n - 1) * 4 + d`

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE DOF_Method, ONLY: Set
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: NODES_FMT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(DOF_) :: obj
REAL(DFP) :: vec(8)

CALL Initiate(obj=obj, tNodes=[2], names=["U"], spacecompo=[2], &
              timecompo=[2], storagefmt=DOF_FMT)

! Test 1: one value per node, space 2, time 2 (dof 4)
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 2], VALUE=[1.0_DFP, 2.0_DFP], &
           ivar=1, spacecompo=2, timecompo=2)
  CALL OK(ALL(ABS(vec - [0, 0, 0, 0, 0, 0, 1, 2]) .LT. tol), &
          "Set5 DOF_FMT: one value per node")
END BLOCK

! Test 2: a single value goes to all nodes, space 1, time 2 (dof 3)
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 2], VALUE=[3.0_DFP], &
           ivar=1, spacecompo=1, timecompo=2)
  CALL OK(ALL(ABS(vec - [0, 0, 0, 0, 3, 3, 0, 0]) .LT. tol), &
          "Set5 DOF_FMT: single value")
END BLOCK

! Test 3: one node, scalar value, space 2, time 1 (dof 2)
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=2, VALUE=5.0_DFP, ivar=1, &
           spacecompo=2, timecompo=1)
  CALL OK(ALL(ABS(vec - [0, 0, 0, 5, 0, 0, 0, 0]) .LT. tol), &
          "Set11 DOF_FMT: one node")
END BLOCK

CALL DEALLOCATE (obj)
CALL Initiate(obj=obj, tNodes=[2], names=["U"], spacecompo=[2], &
              timecompo=[2], storagefmt=NODES_FMT)

! Test 4: one value per node, NODES_FMT, space 2, time 2 (dof 4)
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 2], VALUE=[1.0_DFP, 2.0_DFP], &
           ivar=1, spacecompo=2, timecompo=2)
  CALL OK(ALL(ABS(vec - [0, 0, 0, 1, 0, 0, 0, 2]) .LT. tol), &
          "Set5 NODES_FMT: one value per node")
END BLOCK

! Test 5: one node, scalar value, NODES_FMT, space 1, time 2 (dof 3)
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=2, VALUE=5.0_DFP, ivar=1, &
           spacecompo=1, timecompo=2)
  CALL OK(ALL(ABS(vec - [0, 0, 0, 0, 0, 0, 5, 0]) .LT. tol), &
          "Set11 NODES_FMT: one node")
END BLOCK

CALL DEALLOCATE (obj)
END PROGRAM main

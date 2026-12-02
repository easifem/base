!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing Set for one space component and several time components
!
! One physical variable `U` with 2 space components, 2 time components
! and 2 nodes. The dof of (space s, time t) is `s + (t - 1) * 2`, so
! there are 4 dofs and `vec` has 8 entries.
!
! - DOF_FMT: entry of (node n, dof d) is `(d - 1) * 2 + n`
! - NODES_FMT: entry of (node n, dof d) is `(n - 1) * 4 + d`
!
! For several nodes, `value` is ordered node by node; inside a node it
! follows the order of `timecompo`.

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

! Test 1: one value per (node, time), space 1, time [1, 2] (dofs 1, 3)
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 2], &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], &
           ivar=1, spacecompo=1, timecompo=[1, 2])
  CALL OK(ALL(ABS(vec - [1, 3, 0, 0, 2, 4, 0, 0]) .LT. tol), &
          "Set6 DOF_FMT: one value per node and time")
END BLOCK

! Test 2: a single value, space 2, time [1, 2] (dofs 2, 4)
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[2], VALUE=[9.0_DFP], &
           ivar=1, spacecompo=2, timecompo=[1, 2])
  CALL OK(ALL(ABS(vec - [0, 0, 0, 9, 0, 0, 0, 9]) .LT. tol), &
          "Set6 DOF_FMT: single value")
END BLOCK

! Test 3: one node, scalar value, space 1, time [1, 2] (dofs 1, 3)
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=1, VALUE=5.0_DFP, ivar=1, &
           spacecompo=1, timecompo=[1, 2])
  CALL OK(ALL(ABS(vec - [5, 0, 0, 0, 5, 0, 0, 0]) .LT. tol), &
          "Set12 DOF_FMT: one node")
END BLOCK

CALL DEALLOCATE (obj)
CALL Initiate(obj=obj, tNodes=[2], names=["U"], spacecompo=[2], &
              timecompo=[2], storagefmt=NODES_FMT)

! Test 4: one value per (node, time), NODES_FMT, space 1 (dofs 1, 3)
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 2], &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], &
           ivar=1, spacecompo=1, timecompo=[1, 2])
  CALL OK(ALL(ABS(vec - [1, 0, 2, 0, 3, 0, 4, 0]) .LT. tol), &
          "Set6 NODES_FMT: one value per node and time")
END BLOCK

! Test 5: one node, scalar value, NODES_FMT, space 2 (dofs 2, 4)
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=2, VALUE=7.0_DFP, ivar=1, &
           spacecompo=2, timecompo=[1, 2])
  CALL OK(ALL(ABS(vec - [0, 0, 0, 0, 0, 7, 0, 7]) .LT. tol), &
          "Set12 NODES_FMT: one node")
END BLOCK

CALL DEALLOCATE (obj)
END PROGRAM main

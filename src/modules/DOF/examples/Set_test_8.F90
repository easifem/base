!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing Set with a single value when nodes equal components
!
! One physical variable `U` with 2 space components, 2 time components
! and 2 nodes. The dof of (space s, time t) is `s + (t - 1) * 2`, so
! there are 4 dofs and `vec` has 8 entries.
!
! - DOF_FMT: entry of (node n, dof d) is `(d - 1) * 2 + n`
! - NODES_FMT: entry of (node n, dof d) is `(n - 1) * 4 + d`
!
! `VALUE` has one entry. The number of nodes equals the number of time
! components (obj_Set6) or space components (obj_Set7). Every selected
! entry must get `VALUE(1)`.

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

! Test 1: Set6, 2 nodes, time [1, 2], space 1 (dofs 1, 3)
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 2], VALUE=[9.0_DFP], &
           ivar=1, spacecompo=1, timecompo=[1, 2])
  CALL OK(ALL(ABS(vec - [9, 9, 0, 0, 9, 9, 0, 0]) .LT. tol), &
          "Set6 DOF_FMT: single value, nodes equal time components")
END BLOCK

! Test 2: Set7, 2 nodes, space [1, 2], time 2 (dofs 3, 4)
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 2], VALUE=[9.0_DFP], &
           ivar=1, spacecompo=[1, 2], timecompo=2)
  CALL OK(ALL(ABS(vec - [0, 0, 0, 0, 9, 9, 9, 9]) .LT. tol), &
          "Set7 DOF_FMT: single value, nodes equal space components")
END BLOCK

CALL DEALLOCATE (obj)
CALL Initiate(obj=obj, tNodes=[2], names=["U"], spacecompo=[2], &
              timecompo=[2], storagefmt=NODES_FMT)

! Test 3: Set6, NODES_FMT, time [1, 2], space 1 (dofs 1, 3)
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 2], VALUE=[9.0_DFP], &
           ivar=1, spacecompo=1, timecompo=[1, 2])
  CALL OK(ALL(ABS(vec - [9, 0, 9, 0, 9, 0, 9, 0]) .LT. tol), &
          "Set6 NODES_FMT: single value, nodes equal time components")
END BLOCK

! Test 4: Set7, NODES_FMT, space [1, 2], time 2 (dofs 3, 4)
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 2], VALUE=[9.0_DFP], &
           ivar=1, spacecompo=[1, 2], timecompo=2)
  CALL OK(ALL(ABS(vec - [0, 0, 9, 9, 0, 0, 9, 9]) .LT. tol), &
          "Set7 NODES_FMT: single value, nodes equal space components")
END BLOCK

CALL DEALLOCATE (obj)
END PROGRAM main

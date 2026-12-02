!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing Set for a local dof of one physical variable
!
! Two physical variables: `U` with 2 space components and `P` (scalar),
! each with 3 nodes. Local dof 1 of `P` (ivar=2) is global dof 3.
! Local dof 2 of `U` (ivar=1) is global dof 2. `vec` has 9 entries.
!
! - DOF_FMT: entry of (node n, global dof d) is `(d - 1) * 3 + n`
! - NODES_FMT: entry of (node n, global dof d) is `(n - 1) * 3 + d`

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
REAL(DFP) :: vec(9)

CALL Initiate(obj=obj, tNodes=[3, 3], names=["U", "P"], &
              spacecompo=[2, -1], timecompo=[1, 1], storagefmt=DOF_FMT)

! Test 1: one value per node, ivar=2, idof=1
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 2], VALUE=[1.0_DFP, 2.0_DFP], &
           ivar=2, idof=1)
  CALL OK(ALL(ABS(vec - [0, 0, 0, 0, 0, 0, 1, 2, 0]) .LT. tol), &
          "Set4 DOF_FMT: one value per node")
END BLOCK

! Test 2: a single value goes to all nodes, ivar=1, idof=2
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 2], VALUE=[3.0_DFP], &
           ivar=1, idof=2)
  CALL OK(ALL(ABS(vec - [0, 0, 0, 3, 3, 0, 0, 0, 0]) .LT. tol), &
          "Set4 DOF_FMT: single value")
END BLOCK

! Test 3: one node, scalar value, ivar=2, idof=1
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=3, VALUE=6.0_DFP, ivar=2, idof=1)
  CALL OK(ALL(ABS(vec - [0, 0, 0, 0, 0, 0, 0, 0, 6]) .LT. tol), &
          "Set10 DOF_FMT: one node")
END BLOCK

CALL DEALLOCATE (obj)
CALL Initiate(obj=obj, tNodes=[3, 3], names=["U", "P"], &
              spacecompo=[2, -1], timecompo=[1, 1], storagefmt=NODES_FMT)

! Test 4: one value per node, NODES_FMT, ivar=2, idof=1
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 2], VALUE=[1.0_DFP, 2.0_DFP], &
           ivar=2, idof=1)
  CALL OK(ALL(ABS(vec - [0, 0, 1, 0, 0, 2, 0, 0, 0]) .LT. tol), &
          "Set4 NODES_FMT: one value per node")
END BLOCK

! Test 5: one node, scalar value, NODES_FMT, ivar=1, idof=2
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=3, VALUE=6.0_DFP, ivar=1, idof=2)
  CALL OK(ALL(ABS(vec - [0, 0, 0, 0, 0, 0, 0, 6, 0]) .LT. tol), &
          "Set10 NODES_FMT: one node")
END BLOCK

CALL DEALLOCATE (obj)
END PROGRAM main

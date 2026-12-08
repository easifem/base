!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing Set with one scalar value for all dofs of nodes
!
! One physical variable `U` with 2 space components and 3 nodes,
! so there are 2 degrees of freedom and 6 entries in `vec`.
!
! - DOF_FMT: entry of (node n, dof d) is `(d - 1) * 3 + n`
! - NODES_FMT: entry of (node n, dof d) is `(n - 1) * 2 + d`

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
REAL(DFP) :: vec(6)

CALL Initiate(obj=obj, tNodes=[3], names=["U"], spacecompo=[2], &
              timecompo=[1], storagefmt=DOF_FMT)

! Test 1: several nodes, DOF_FMT
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[2, 3], VALUE=7.0_DFP)
  CALL OK(ALL(ABS(vec - [0, 7, 7, 0, 7, 7]) .LT. tol), &
          "Set2 DOF_FMT: several nodes")
END BLOCK

! Test 2: one node, DOF_FMT
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=2, VALUE=9.0_DFP)
  CALL OK(ALL(ABS(vec - [0, 9, 0, 0, 9, 0]) .LT. tol), &
          "Set8 DOF_FMT: one node")
END BLOCK

CALL DEALLOCATE (obj)
CALL Initiate(obj=obj, tNodes=[3], names=["U"], spacecompo=[2], &
              timecompo=[1], storagefmt=NODES_FMT)

! Test 3: several nodes, NODES_FMT
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[2, 3], VALUE=7.0_DFP)
  CALL OK(ALL(ABS(vec - [0, 0, 7, 7, 7, 7]) .LT. tol), &
          "Set2 NODES_FMT: several nodes")
END BLOCK

! Test 4: one node, NODES_FMT
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=1, VALUE=9.0_DFP)
  CALL OK(ALL(ABS(vec - [9, 9, 0, 0, 0, 0]) .LT. tol), &
          "Set8 NODES_FMT: one node")
END BLOCK

CALL DEALLOCATE (obj)
END PROGRAM main

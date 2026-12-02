!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing Set for one global degree of freedom
!
! Two physical variables: `U` with 2 space components and `P` (scalar),
! each with 3 nodes. The global dofs are 1, 2 (`U`) and 3 (`P`), so
! `vec` has 9 entries.
!
! - DOF_FMT: entry of (node n, dof d) is `(d - 1) * 3 + n`
! - NODES_FMT: entry of (node n, dof d) is `(n - 1) * 3 + d`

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

! Test 1: one value per node, global dof 3 (that is `P`)
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 3], VALUE=[1.0_DFP, 2.0_DFP], &
           idof=3)
  CALL OK(ALL(ABS(vec - [0, 0, 0, 0, 0, 0, 1, 0, 2]) .LT. tol), &
          "Set3 DOF_FMT: one value per node")
END BLOCK

! Test 2: a single value goes to all nodes
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 3], VALUE=[4.0_DFP], idof=2)
  CALL OK(ALL(ABS(vec - [0, 0, 0, 4, 0, 4, 0, 0, 0]) .LT. tol), &
          "Set3 DOF_FMT: single value")
END BLOCK

! Test 3: one node, scalar value
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=2, VALUE=5.0_DFP, idof=3)
  CALL OK(ALL(ABS(vec - [0, 0, 0, 0, 0, 0, 0, 5, 0]) .LT. tol), &
          "Set9 DOF_FMT: one node")
END BLOCK

CALL DEALLOCATE (obj)
CALL Initiate(obj=obj, tNodes=[3, 3], names=["U", "P"], &
              spacecompo=[2, -1], timecompo=[1, 1], storagefmt=NODES_FMT)

! Test 4: one value per node, NODES_FMT
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 3], VALUE=[1.0_DFP, 2.0_DFP], &
           idof=3)
  CALL OK(ALL(ABS(vec - [0, 0, 1, 0, 0, 0, 0, 0, 2]) .LT. tol), &
          "Set3 NODES_FMT: one value per node")
END BLOCK

! Test 5: one node, scalar value, NODES_FMT
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=2, VALUE=5.0_DFP, idof=2)
  CALL OK(ALL(ABS(vec - [0, 0, 0, 0, 5, 0, 0, 0, 0]) .LT. tol), &
          "Set9 NODES_FMT: one node")
END BLOCK

CALL DEALLOCATE (obj)
END PROGRAM main

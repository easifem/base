!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing Set with nodal values of all degrees of freedom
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
USE GlobalData, ONLY: DofToNodes
USE GlobalData, ONLY: NODES_FMT
USE GlobalData, ONLY: NodesToDOF
USE GlobalData, ONLY: NONE
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(DOF_) :: obj
REAL(DFP) :: vec(6)

CALL Initiate(obj=obj, tNodes=[3], names=["U"], spacecompo=[2], &
              timecompo=[1], storagefmt=DOF_FMT)

! Test 1: DOF_FMT, one value goes to all dofs of the nodes
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 3], VALUE=[5.0_DFP], &
           conversion=[NONE])
  CALL OK(ALL(ABS(vec - [5, 0, 5, 5, 0, 5]) .LT. tol), &
          "Set1 DOF_FMT: single value")
END BLOCK

! Test 2: DOF_FMT, SIZE(value) == SIZE(nodenum), same values per dof
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 3], VALUE=[1.0_DFP, 2.0_DFP], &
           conversion=[NONE])
  CALL OK(ALL(ABS(vec - [1, 0, 2, 1, 0, 2]) .LT. tol), &
          "Set1 DOF_FMT: one value per node")
END BLOCK

! Test 3: DOF_FMT, value in DOF_FMT (no conversion)
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 3], &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], conversion=[NONE])
  CALL OK(ALL(ABS(vec - [1, 0, 2, 3, 0, 4]) .LT. tol), &
          "Set1 DOF_FMT: value in DOF_FMT")
END BLOCK

! Test 4: DOF_FMT, value in NODES_FMT (conversion NodesToDOF)
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 3], &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], &
           conversion=[NodesToDOF])
  CALL OK(ALL(ABS(vec - [1, 0, 3, 2, 0, 4]) .LT. tol), &
          "Set1 DOF_FMT: value in NODES_FMT")
END BLOCK

CALL DEALLOCATE (obj)
CALL Initiate(obj=obj, tNodes=[3], names=["U"], spacecompo=[2], &
              timecompo=[1], storagefmt=NODES_FMT)

! Test 5: NODES_FMT, one value goes to all dofs of the nodes
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 3], VALUE=[5.0_DFP], &
           conversion=[NONE])
  CALL OK(ALL(ABS(vec - [5, 5, 0, 0, 5, 5]) .LT. tol), &
          "Set1 NODES_FMT: single value")
END BLOCK

! Test 6: NODES_FMT, SIZE(value) == SIZE(nodenum), same values per dof
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 3], VALUE=[1.0_DFP, 2.0_DFP], &
           conversion=[NONE])
  CALL OK(ALL(ABS(vec - [1, 1, 0, 0, 2, 2]) .LT. tol), &
          "Set1 NODES_FMT: one value per node")
END BLOCK

! Test 7: NODES_FMT, value in NODES_FMT (no conversion)
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 3], &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], conversion=[NONE])
  CALL OK(ALL(ABS(vec - [1, 2, 0, 0, 3, 4]) .LT. tol), &
          "Set1 NODES_FMT: value in NODES_FMT")
END BLOCK

! Test 8: NODES_FMT, value in DOF_FMT (conversion DofToNodes)
BLOCK
  vec = 0.0_DFP
  CALL Set(vec=vec, obj=obj, nodenum=[1, 3], &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], &
           conversion=[DofToNodes])
  CALL OK(ALL(ABS(vec - [1, 3, 0, 0, 2, 4]) .LT. tol), &
          "Set1 NODES_FMT: value in DOF_FMT")
END BLOCK

CALL DEALLOCATE (obj)
END PROGRAM main

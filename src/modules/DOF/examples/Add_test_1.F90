!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing Add (obj_Add1) for all nodal values of all dofs

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: Add
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: DOFToNodes
USE GlobalData, ONLY: NODES_FMT
USE GlobalData, ONLY: NodesToDOF
USE GlobalData, ONLY: NONE
USE Test_Method, ONLY: OK
IMPLICIT NONE

! One vector variable "U" with 2 space components and 3 nodes, so
! tdof = 2 and the size of vec is 6.
! NODES_FMT: vec = [u1(1), u2(1), u1(2), u2(2), u1(3), u2(3)]
! DOF_FMT:   vec = [u1(1), u1(2), u1(3), u2(1), u2(2), u2(3)]
TYPE(DOF_) :: objNodes, objDOF
REAL(DFP) :: vec(6)

CALL Initiate(obj=objNodes, tNodes=[3], names=["U"], spacecompo=[2], &
              timecompo=[1], storagefmt=NODES_FMT)
CALL Initiate(obj=objDOF, tNodes=[3], names=["U"], spacecompo=[2], &
              timecompo=[1], storagefmt=DOF_FMT)

! Test 1: NODES_FMT, one value per node, added to every dof of the node
BLOCK
  vec = 1.0_DFP
  CALL Add(vec=vec, obj=objNodes, nodenum=[1, 3], &
           VALUE=[10.0_DFP, 20.0_DFP], scale=2.0_DFP, conversion=[NONE])
  CALL OK(isEqual(vec, [21.0_DFP, 21.0_DFP, 1.0_DFP, 1.0_DFP, &
                        41.0_DFP, 41.0_DFP]), &
          "Add1: NODES_FMT, size(value) = size(nodenum)")
END BLOCK

! Test 2: NODES_FMT, one value for all nodes and all dofs
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objNodes, nodenum=[2, 3], VALUE=[5.0_DFP], &
           scale=1.0_DFP, conversion=[NONE])
  CALL OK(isEqual(vec, [0.0_DFP, 0.0_DFP, 5.0_DFP, 5.0_DFP, &
                        5.0_DFP, 5.0_DFP]), &
          "Add1: NODES_FMT, size(value) = 1")
END BLOCK

! Test 3: NODES_FMT, value in nodes format (no conversion)
! value = [u1(1), u2(1), u1(3), u2(3)]
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objNodes, nodenum=[1, 3], &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], scale=1.0_DFP, &
           conversion=[NONE])
  CALL OK(isEqual(vec, [1.0_DFP, 2.0_DFP, 0.0_DFP, 0.0_DFP, &
                        3.0_DFP, 4.0_DFP]), &
          "Add1: NODES_FMT, value in nodes format")
END BLOCK

! Test 4: NODES_FMT, value in dof format, conversion = DOFToNodes
! value = [u1(1), u1(3), u2(1), u2(3)]
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objNodes, nodenum=[1, 3], &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], scale=1.0_DFP, &
           conversion=[DOFToNodes])
  CALL OK(isEqual(vec, [1.0_DFP, 3.0_DFP, 0.0_DFP, 0.0_DFP, &
                        2.0_DFP, 4.0_DFP]), &
          "Add1: NODES_FMT, DOFToNodes")
END BLOCK

! Test 5: DOF_FMT, one value per node, added to every dof of the node
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objDOF, nodenum=[1, 3], &
           VALUE=[10.0_DFP, 20.0_DFP], scale=2.0_DFP, conversion=[NONE])
  CALL OK(isEqual(vec, [20.0_DFP, 0.0_DFP, 40.0_DFP, 20.0_DFP, &
                        0.0_DFP, 40.0_DFP]), &
          "Add1: DOF_FMT, size(value) = size(nodenum)")
END BLOCK

! Test 6: DOF_FMT, one value for all nodes and all dofs
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objDOF, nodenum=[2], VALUE=[5.0_DFP], &
           scale=1.0_DFP, conversion=[NONE])
  CALL OK(isEqual(vec, [0.0_DFP, 5.0_DFP, 0.0_DFP, 0.0_DFP, &
                        5.0_DFP, 0.0_DFP]), &
          "Add1: DOF_FMT, size(value) = 1")
END BLOCK

! Test 7: DOF_FMT, value in dof format (no conversion)
! value = [u1(1), u1(3), u2(1), u2(3)]
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objDOF, nodenum=[1, 3], &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], scale=1.0_DFP, &
           conversion=[NONE])
  CALL OK(isEqual(vec, [1.0_DFP, 0.0_DFP, 2.0_DFP, 3.0_DFP, &
                        0.0_DFP, 4.0_DFP]), &
          "Add1: DOF_FMT, value in dof format")
END BLOCK

! Test 8: DOF_FMT, value in nodes format, conversion = NodesToDOF
! value = [u1(1), u2(1), u1(3), u2(3)]
BLOCK
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=objDOF, nodenum=[1, 3], &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], scale=1.0_DFP, &
           conversion=[NodesToDOF])
  CALL OK(isEqual(vec, [1.0_DFP, 0.0_DFP, 3.0_DFP, 2.0_DFP, &
                        0.0_DFP, 4.0_DFP]), &
          "Add1: DOF_FMT, NodesToDOF")
END BLOCK

CALL DEALLOCATE(objNodes)
CALL DEALLOCATE(objDOF)

CONTAINS

PURE FUNCTION isEqual(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  REAL(DFP), INTENT(IN) :: b(:)
  LOGICAL :: ans
  ans = SIZE(a) .EQ. SIZE(b)
  IF (.NOT. ans) RETURN
  ans = MAXVAL(ABS(a - b)) .LT. 1.0E-10_DFP
END FUNCTION isEqual

END PROGRAM main

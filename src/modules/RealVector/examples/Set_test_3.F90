!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Set of all degrees of freedom at given nodes
! (obj_Set8, obj_Set9 and obj_Set20)
!
! The DOF object has one variable "U" with 2 components on 4 nodes.
! In DOF_FMT the entry of node n and dof d is (d-1)*4+n.
! In NODES_FMT the entry of node n and dof d is (n-1)*2+d.

PROGRAM main
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE DOF_Method, ONLY: DOF_Deallocate => DEALLOCATE
USE DOF_Method, ONLY: DOF_Initiate => Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DofToNodes
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: NONE
USE GlobalData, ONLY: NodesToDOF
USE RealVector_Method, ONLY: DEALLOCATE
USE RealVector_Method, ONLY: Initiate
USE RealVector_Method, ONLY: Set
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(RealVector_) :: obj
TYPE(DOF_) :: dofobj, dofnodes

CALL DOF_Initiate(obj=dofobj, tNodes=[4_I4B], names=["U"], &
                  spacecompo=[2_I4B], timecompo=[1_I4B], &
                  storagefmt=FMT_DOF)
CALL DOF_Initiate(obj=dofnodes, tNodes=[4_I4B], names=["U"], &
                  spacecompo=[2_I4B], timecompo=[1_I4B], &
                  storagefmt=FMT_NODES)
CALL Initiate(obj, 8_I4B)

! Test 1: obj_Set9, DOF_FMT, all dofs of nodes 2 and 3 set to 5
BLOCK
  REAL(DFP) :: expected(8)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([2, 3, 6, 7]) = 5.0_DFP
  CALL Set(obj, dofobj, nodenum=[2_I4B, 3_I4B], VALUE=5.0_DFP)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set9: DOF_FMT")
END BLOCK

! Test 2: obj_Set20, DOF_FMT, all dofs of node 4 set to -1
BLOCK
  REAL(DFP) :: expected(8)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([4, 8]) = -1.0_DFP
  CALL Set(obj, dofobj, nodenum=4_I4B, VALUE=-1.0_DFP)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set20: DOF_FMT")
END BLOCK

! Test 3: obj_Set8, DOF_FMT, SIZE(VALUE) = SIZE(nodenum):
! every dof gets the same nodal values
BLOCK
  REAL(DFP) :: expected(8)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([1, 3, 5, 7]) = [1.0_DFP, 3.0_DFP, 1.0_DFP, 3.0_DFP]
  CALL Set(obj, dofobj, nodenum=[1_I4B, 3_I4B], &
           VALUE=[1.0_DFP, 3.0_DFP], conversion=[NONE])
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set8: DOF_FMT, one value per node")
END BLOCK

! Test 4: obj_Set8, DOF_FMT, VALUE in nodes format, NodesToDOF
BLOCK
  REAL(DFP) :: expected(8)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([1, 5, 2, 6]) = [11.0_DFP, 12.0_DFP, 21.0_DFP, 22.0_DFP]
  CALL Set(obj, dofobj, nodenum=[1_I4B, 2_I4B], &
           VALUE=[11.0_DFP, 12.0_DFP, 21.0_DFP, 22.0_DFP], &
           conversion=[NodesToDOF])
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set8: DOF_FMT, NodesToDOF")
END BLOCK

! Test 5: obj_Set8, DOF_FMT, VALUE in dof format, no conversion
BLOCK
  REAL(DFP) :: expected(8)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([1, 5, 2, 6]) = [11.0_DFP, 12.0_DFP, 21.0_DFP, 22.0_DFP]
  CALL Set(obj, dofobj, nodenum=[1_I4B, 2_I4B], &
           VALUE=[11.0_DFP, 21.0_DFP, 12.0_DFP, 22.0_DFP], &
           conversion=[NONE])
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set8: DOF_FMT, no conversion")
END BLOCK

! Test 6: obj_Set8, NODES_FMT, VALUE in dof format, DofToNodes
BLOCK
  REAL(DFP) :: expected(8)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([1, 3, 2, 4]) = [11.0_DFP, 21.0_DFP, 12.0_DFP, 22.0_DFP]
  CALL Set(obj, dofnodes, nodenum=[1_I4B, 2_I4B], &
           VALUE=[11.0_DFP, 21.0_DFP, 12.0_DFP, 22.0_DFP], &
           conversion=[DofToNodes])
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set8: NODES_FMT, DofToNodes")
END BLOCK

! Test 7: obj_Set9, NODES_FMT, all dofs of node 3 set to 5
BLOCK
  REAL(DFP) :: expected(8)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([5, 6]) = 5.0_DFP
  CALL Set(obj, dofnodes, nodenum=[3_I4B], VALUE=5.0_DFP)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set9: NODES_FMT")
END BLOCK

! Test 8: obj_Set20, NODES_FMT, all dofs of node 4 set to -1
BLOCK
  REAL(DFP) :: expected(8)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([7, 8]) = -1.0_DFP
  CALL Set(obj, dofnodes, nodenum=4_I4B, VALUE=-1.0_DFP)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set20: NODES_FMT")
END BLOCK

CALL DEALLOCATE(obj)
CALL DOF_Deallocate(dofobj)
CALL DOF_Deallocate(dofnodes)
END PROGRAM main

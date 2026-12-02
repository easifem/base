!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Set of one degree of freedom on a strided range of
! nodes (obj_Set30 and obj_Set31)
!
! The DOF objects have one variable "U" with 2 components on 4 nodes.
! In DOF_FMT the entry of node n and dof d is (d-1)*4+n.
! In NODES_FMT the entry of node n and dof d is (n-1)*2+d.

PROGRAM main
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE DOF_Method, ONLY: DOF_Deallocate => DEALLOCATE
USE DOF_Method, ONLY: DOF_Initiate => Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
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

! Test 1: obj_Set30, DOF_FMT, dof 2 at nodes 1:4:2 to a scalar
BLOCK
  REAL(DFP) :: expected(8)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([5, 7]) = 3.0_DFP
  CALL Set(obj, dofobj, istart=1_I4B, iend=4_I4B, stride=2_I4B, &
           VALUE=3.0_DFP, idof=2_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set30: DOF_FMT")
END BLOCK

! Test 2: obj_Set30, NODES_FMT, dof 2 at nodes 1:4:2 to a scalar
BLOCK
  REAL(DFP) :: expected(8)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([2, 6]) = 3.0_DFP
  CALL Set(obj, dofnodes, istart=1_I4B, iend=4_I4B, stride=2_I4B, &
           VALUE=3.0_DFP, idof=2_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set30: NODES_FMT")
END BLOCK

! Test 3: obj_Set31, DOF_FMT, dof 1 at nodes 2:4:2 from a vector
BLOCK
  REAL(DFP) :: expected(8)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([2, 4]) = [20.0_DFP, 40.0_DFP]
  CALL Set(obj, dofobj, istart=2_I4B, iend=4_I4B, stride=2_I4B, &
           VALUE=[20.0_DFP, 40.0_DFP], idof=1_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set31: DOF_FMT")
END BLOCK

! Test 4: obj_Set31, NODES_FMT, dof 1 at nodes 2:4:2 from a vector
BLOCK
  REAL(DFP) :: expected(8)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([3, 7]) = [20.0_DFP, 40.0_DFP]
  CALL Set(obj, dofnodes, istart=2_I4B, iend=4_I4B, stride=2_I4B, &
           VALUE=[20.0_DFP, 40.0_DFP], idof=1_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set31: NODES_FMT")
END BLOCK

! Test 5: obj_Set31, negative stride: nodes 4 and 1 in this order
BLOCK
  REAL(DFP) :: expected(8)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([4, 1]) = [40.0_DFP, 10.0_DFP]
  CALL Set(obj, dofobj, istart=4_I4B, iend=1_I4B, stride=-3_I4B, &
           VALUE=[40.0_DFP, 10.0_DFP], idof=1_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set31: negative stride")
END BLOCK

CALL DEALLOCATE(obj)
CALL DOF_Deallocate(dofobj)
CALL DOF_Deallocate(dofnodes)
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Add of one dof on a range of nodes
!
! The DOF_ object has one vector variable U with two space components
! on four nodes. In NODES_FMT the entry of dof d at node n is
! (n - 1) * 2 + d.

PROGRAM main
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE DOF_Method, ONLY: DOF_Deallocate => DEALLOCATE
USE DOF_Method, ONLY: DOF_Initiate => Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: NODES_FMT
USE RealVector_Method, ONLY: Add
USE RealVector_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: dofobj
TYPE(RealVector_) :: vec
REAL(DFP) :: expected(8)

CALL DOF_Initiate(obj=dofobj, tNodes=[4_I4B], names=["U"], &
                  spacecompo=[2_I4B], timecompo=[1_I4B], &
                  storagefmt=NODES_FMT)
CALL Initiate(obj=vec, dofobj=dofobj)

! Test 1: scalar VALUE added to dof 2 of nodes 1:4:2
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofobj, istart=1_I4B, iend=4_I4B, &
           stride=2_I4B, VALUE=5.0_DFP, idof=2_I4B, scale=1.0_DFP)
  expected = 0.0_DFP
  expected([2, 6]) = 5.0_DFP
  CALL OK(ALL(vec%val .EQ. expected), "Add: node range, scalar VALUE")
END BLOCK

! Test 2: array VALUE added to dof 1 of nodes 2:4:2
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofobj, istart=2_I4B, iend=4_I4B, &
           stride=2_I4B, VALUE=[1.0_DFP, 2.0_DFP], idof=1_I4B, &
           scale=2.0_DFP)
  expected = 0.0_DFP
  expected(3) = 2.0_DFP
  expected(7) = 4.0_DFP
  CALL OK(ALL(vec%val .EQ. expected), "Add: node range, array VALUE")
END BLOCK

! Test 3: a negative stride walks the nodes 4:1:-3 backwards
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofobj, istart=4_I4B, iend=1_I4B, &
           stride=-3_I4B, VALUE=[1.0_DFP, 2.0_DFP], idof=2_I4B, &
           scale=1.0_DFP)
  expected = 0.0_DFP
  expected(8) = 1.0_DFP
  expected(2) = 2.0_DFP
  CALL OK(ALL(vec%val .EQ. expected), "Add: node range, negative stride")
END BLOCK

DEALLOCATE (vec%val)
CALL DOF_Deallocate(dofobj)
END PROGRAM main

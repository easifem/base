!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Add of a scalar at one node
!
! The DOF_ object has one variable U with two space components and
! two time components on two nodes. The global dof of
! (spacecompo, timecompo) is spacecompo + (timecompo - 1) * 2. In
! NODES_FMT the entry of dof d at node n is (n - 1) * 4 + d.

PROGRAM main
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE DOF_Method, ONLY: DOF_Deallocate => DEALLOCATE
USE DOF_Method, ONLY: DOF_Initiate => Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: NODES_FMT
USE RealVector_Method, ONLY: Add
USE RealVector_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: dofobj
TYPE(RealVector_) :: vec
REAL(DFP) :: expected(8)

CALL DOF_Initiate(obj=dofobj, tNodes=[2_I4B], names=["U"], &
                  spacecompo=[2_I4B], timecompo=[2_I4B], &
                  storagefmt=NODES_FMT)
CALL Initiate(obj=vec, dofobj=dofobj)

! Test 1: VALUE added to all dofs of node 2
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofobj, nodenum=2_I4B, VALUE=1.0_DFP, &
           scale=2.0_DFP)
  expected = 0.0_DFP
  expected(5:8) = 2.0_DFP
  CALL OK(ALL(vec%val .EQ. expected), "Add: one node, all dofs")
END BLOCK

! Test 2: VALUE added to global dof 3 of node 1
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofobj, nodenum=1_I4B, VALUE=4.0_DFP, &
           scale=1.0_DFP, idof=3_I4B)
  expected = 0.0_DFP
  expected(3) = 4.0_DFP
  CALL OK(ALL(vec%val .EQ. expected), "Add: one node, idof")
END BLOCK

! Test 3: VALUE added to local dof 4 of variable 1 at node 2
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofobj, nodenum=2_I4B, VALUE=1.0_DFP, &
           scale=-1.0_DFP, ivar=1_I4B, idof=4_I4B)
  expected = 0.0_DFP
  expected(8) = -1.0_DFP
  CALL OK(ALL(vec%val .EQ. expected), "Add: one node, ivar, idof")
END BLOCK

! Test 4: VALUE added to (spacecompo, timecompo) = (2, 2) at node 1
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofobj, nodenum=1_I4B, VALUE=2.0_DFP, &
           scale=1.0_DFP, ivar=1_I4B, spacecompo=2_I4B, &
           timecompo=2_I4B)
  expected = 0.0_DFP
  expected(4) = 2.0_DFP
  CALL OK(ALL(vec%val .EQ. expected), &
          "Add: one node, spacecompo, timecompo")
END BLOCK

! Test 5: VALUE added to spacecompo 1 and timecompo 1, 2 at node 2
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofobj, nodenum=2_I4B, VALUE=3.0_DFP, &
           scale=1.0_DFP, ivar=1_I4B, spacecompo=1_I4B, &
           timecompo=[1_I4B, 2_I4B])
  expected = 0.0_DFP
  expected([5, 7]) = 3.0_DFP
  CALL OK(ALL(vec%val .EQ. expected), "Add: one node, timecompo(:)")
END BLOCK

! Test 6: VALUE added to spacecompo 1, 2 and timecompo 2 at node 1
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofobj, nodenum=1_I4B, VALUE=1.0_DFP, &
           scale=0.5_DFP, ivar=1_I4B, spacecompo=[1_I4B, 2_I4B], &
           timecompo=2_I4B)
  expected = 0.0_DFP
  expected([3, 4]) = 0.5_DFP
  CALL OK(ALL(vec%val .EQ. expected), "Add: one node, spacecompo(:)")
END BLOCK

! Test 7: idof in DOF_FMT; the entry of dof d at node n is
! (d - 1) * 2 + n
BLOCK
  TYPE(DOF_) :: dofFmt
  CALL DOF_Initiate(obj=dofFmt, tNodes=[2_I4B], names=["U"], &
                    spacecompo=[2_I4B], timecompo=[2_I4B], &
                    storagefmt=DOF_FMT)
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofFmt, nodenum=2_I4B, VALUE=4.0_DFP, &
           scale=1.0_DFP, idof=3_I4B)
  expected = 0.0_DFP
  expected(6) = 4.0_DFP
  CALL OK(ALL(vec%val .EQ. expected), "Add: one node, idof, DOF_FMT")
  CALL DOF_Deallocate(dofFmt)
END BLOCK

DEALLOCATE (vec%val)
CALL DOF_Deallocate(dofobj)
END PROGRAM main

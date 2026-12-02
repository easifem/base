!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Add by space and time components on a list of nodes
!
! The DOF_ object has one variable U with two space components and
! two time components on two nodes. The global dof of
! (spacecompo, timecompo) is spacecompo + (timecompo - 1) * 2, so
! (1,1) = 1, (2,1) = 2, (1,2) = 3, (2,2) = 4. In NODES_FMT the entry
! of dof d at node n is (n - 1) * 4 + d.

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

CALL DOF_Initiate(obj=dofobj, tNodes=[2_I4B], names=["U"], &
                  spacecompo=[2_I4B], timecompo=[2_I4B], &
                  storagefmt=NODES_FMT)
CALL Initiate(obj=vec, dofobj=dofobj)

! Test 1: one space and one time component, array VALUE
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofobj, nodenum=[1_I4B, 2_I4B], &
           VALUE=[1.0_DFP, 2.0_DFP], scale=1.0_DFP, ivar=1_I4B, &
           spacecompo=2_I4B, timecompo=1_I4B)
  expected = 0.0_DFP
  expected(2) = 1.0_DFP
  expected(6) = 2.0_DFP
  CALL OK(ALL(vec%val .EQ. expected), &
          "Add: spacecompo, timecompo, array VALUE")
END BLOCK

! Test 2: one space and one time component, scalar VALUE
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofobj, nodenum=[1_I4B, 2_I4B], &
           VALUE=3.0_DFP, scale=1.0_DFP, ivar=1_I4B, &
           spacecompo=1_I4B, timecompo=2_I4B)
  expected = 0.0_DFP
  expected([3, 7]) = 3.0_DFP
  CALL OK(ALL(vec%val .EQ. expected), &
          "Add: spacecompo, timecompo, scalar VALUE")
END BLOCK

! Test 3: several time components, array VALUE; VALUE is ordered
! node by node, and time components inside each node
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofobj, nodenum=[1_I4B, 2_I4B], &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], scale=1.0_DFP, &
           ivar=1_I4B, spacecompo=1_I4B, timecompo=[1_I4B, 2_I4B])
  expected = 0.0_DFP
  expected([1, 3, 5, 7]) = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
  CALL OK(ALL(vec%val .EQ. expected), &
          "Add: timecompo(:), array VALUE")
END BLOCK

! Test 4: several time components, scalar VALUE
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofobj, nodenum=[2_I4B], VALUE=5.0_DFP, &
           scale=1.0_DFP, ivar=1_I4B, spacecompo=2_I4B, &
           timecompo=[1_I4B, 2_I4B])
  expected = 0.0_DFP
  expected([6, 8]) = 5.0_DFP
  CALL OK(ALL(vec%val .EQ. expected), &
          "Add: timecompo(:), scalar VALUE")
END BLOCK

! Test 5: several space components, array VALUE; VALUE is ordered
! node by node, and space components inside each node
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofobj, nodenum=[1_I4B, 2_I4B], &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], scale=1.0_DFP, &
           ivar=1_I4B, spacecompo=[1_I4B, 2_I4B], timecompo=2_I4B)
  expected = 0.0_DFP
  expected([3, 4, 7, 8]) = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
  CALL OK(ALL(vec%val .EQ. expected), &
          "Add: spacecompo(:), array VALUE")
END BLOCK

! Test 6: several space components, scalar VALUE
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofobj, nodenum=[1_I4B], VALUE=2.0_DFP, &
           scale=3.0_DFP, ivar=1_I4B, spacecompo=[1_I4B, 2_I4B], &
           timecompo=1_I4B)
  expected = 0.0_DFP
  expected([1, 2]) = 6.0_DFP
  CALL OK(ALL(vec%val .EQ. expected), &
          "Add: spacecompo(:), scalar VALUE")
END BLOCK

DEALLOCATE (vec%val)
CALL DOF_Deallocate(dofobj)
END PROGRAM main

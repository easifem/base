!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Add on all degrees of freedom of a list of nodes
!
! The DOF_ object has one vector variable U with two space components
! on three nodes. In NODES_FMT the vector is
! [Ux1, Uy1, Ux2, Uy2, Ux3, Uy3]; in DOF_FMT it is
! [Ux1, Ux2, Ux3, Uy1, Uy2, Uy3].

PROGRAM main
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE DOF_Method, ONLY: DOF_Deallocate => DEALLOCATE
USE DOF_Method, ONLY: DOF_Initiate => Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: DofToNodes
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: NODES_FMT
USE GlobalData, ONLY: NONE
USE GlobalData, ONLY: NodesToDOF
USE RealVector_Method, ONLY: Add
USE RealVector_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: nodesDOF, dofDOF
TYPE(RealVector_) :: vec

CALL DOF_Initiate(obj=nodesDOF, tNodes=[3_I4B], names=["U"], &
                  spacecompo=[2_I4B], timecompo=[1_I4B], &
                  storagefmt=NODES_FMT)
CALL DOF_Initiate(obj=dofDOF, tNodes=[3_I4B], names=["U"], &
                  spacecompo=[2_I4B], timecompo=[1_I4B], &
                  storagefmt=DOF_FMT)
CALL Initiate(obj=vec, dofobj=nodesDOF)

! Test 1: scalar VALUE added to all dofs of nodes 1 and 3
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=nodesDOF, nodenum=[1_I4B, 3_I4B], &
           VALUE=1.0_DFP, scale=2.0_DFP)
  CALL OK(ALL(vec%val .EQ. [2.0_DFP, 2.0_DFP, 0.0_DFP, 0.0_DFP, &
                            2.0_DFP, 2.0_DFP]), &
          "Add: scalar VALUE, NODES_FMT")
END BLOCK

! Test 2: scalar VALUE added to all dofs of node 2, DOF_FMT
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofDOF, nodenum=[2_I4B], &
           VALUE=5.0_DFP, scale=1.0_DFP)
  CALL OK(ALL(vec%val .EQ. [0.0_DFP, 5.0_DFP, 0.0_DFP, 0.0_DFP, &
                            5.0_DFP, 0.0_DFP]), &
          "Add: scalar VALUE, DOF_FMT")
END BLOCK

! Test 3: SIZE(VALUE) = SIZE(nodenum): VALUE(i) goes to all dofs of
! node nodenum(i)
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=nodesDOF, nodenum=[2_I4B, 3_I4B], &
           VALUE=[1.0_DFP, 2.0_DFP], scale=1.0_DFP, conversion=[NONE])
  CALL OK(ALL(vec%val .EQ. [0.0_DFP, 0.0_DFP, 1.0_DFP, 1.0_DFP, &
                            2.0_DFP, 2.0_DFP]), &
          "Add: one VALUE per node")
END BLOCK

! Test 4: SIZE(VALUE) = 1: VALUE(1) goes to all dofs of all nodes
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=nodesDOF, nodenum=[1_I4B, 2_I4B], &
           VALUE=[7.0_DFP], scale=1.0_DFP, conversion=[NONE])
  CALL OK(ALL(vec%val .EQ. [7.0_DFP, 7.0_DFP, 7.0_DFP, 7.0_DFP, &
                            0.0_DFP, 0.0_DFP]), &
          "Add: VALUE of size 1")
END BLOCK

! Test 5: VALUE in nodes format, vec in NODES_FMT, no conversion
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=nodesDOF, nodenum=[1_I4B, 3_I4B], &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], scale=1.0_DFP, &
           conversion=[NONE])
  CALL OK(ALL(vec%val .EQ. [1.0_DFP, 2.0_DFP, 0.0_DFP, 0.0_DFP, &
                            3.0_DFP, 4.0_DFP]), &
          "Add: NODES_FMT, conversion NONE")
END BLOCK

! Test 6: VALUE in dof format [Ux1, Ux3, Uy1, Uy3], vec in NODES_FMT
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=nodesDOF, nodenum=[1_I4B, 3_I4B], &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], scale=1.0_DFP, &
           conversion=[DofToNodes])
  CALL OK(ALL(vec%val .EQ. [1.0_DFP, 3.0_DFP, 0.0_DFP, 0.0_DFP, &
                            2.0_DFP, 4.0_DFP]), &
          "Add: NODES_FMT, conversion DofToNodes")
END BLOCK

! Test 7: VALUE in nodes format [Ux1, Uy1, Ux3, Uy3], vec in DOF_FMT
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofDOF, nodenum=[1_I4B, 3_I4B], &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], scale=1.0_DFP, &
           conversion=[NodesToDOF])
  CALL OK(ALL(vec%val .EQ. [1.0_DFP, 0.0_DFP, 3.0_DFP, 2.0_DFP, &
                            0.0_DFP, 4.0_DFP]), &
          "Add: DOF_FMT, conversion NodesToDOF")
END BLOCK

DEALLOCATE (vec%val)
CALL DOF_Deallocate(nodesDOF)
CALL DOF_Deallocate(dofDOF)
END PROGRAM main

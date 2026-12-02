!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Add of the nodal values of whole degrees of freedom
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
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: NODES_FMT
USE RealVector_Method, ONLY: Add
USE RealVector_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: nodesDOF, dofDOF
TYPE(RealVector_) :: vec
REAL(DFP) :: table(3, 2)

CALL DOF_Initiate(obj=nodesDOF, tNodes=[3_I4B], names=["U"], &
                  spacecompo=[2_I4B], timecompo=[1_I4B], &
                  storagefmt=NODES_FMT)
CALL DOF_Initiate(obj=dofDOF, tNodes=[3_I4B], names=["U"], &
                  spacecompo=[2_I4B], timecompo=[1_I4B], &
                  storagefmt=DOF_FMT)
CALL Initiate(obj=vec, dofobj=nodesDOF)

! Column idof of table holds the nodal values of dof idof
table(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
table(:, 2) = [10.0_DFP, 20.0_DFP, 30.0_DFP]

! Test 1: table of nodal values of all dofs, NODES_FMT
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=nodesDOF, VALUE=table, scale=2.0_DFP)
  CALL OK(ALL(vec%val .EQ. [2.0_DFP, 20.0_DFP, 4.0_DFP, 40.0_DFP, &
                            6.0_DFP, 60.0_DFP]), &
          "Add: table of all dofs, NODES_FMT")
END BLOCK

! Test 2: table of nodal values of all dofs, DOF_FMT
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofDOF, VALUE=table, scale=1.0_DFP)
  CALL OK(ALL(vec%val .EQ. [1.0_DFP, 2.0_DFP, 3.0_DFP, 10.0_DFP, &
                            20.0_DFP, 30.0_DFP]), &
          "Add: table of all dofs, DOF_FMT")
END BLOCK

! Test 3: nodal values of global dof 2
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=nodesDOF, VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP], &
           scale=1.0_DFP, idof=2_I4B)
  CALL OK(ALL(vec%val .EQ. [0.0_DFP, 1.0_DFP, 0.0_DFP, 2.0_DFP, &
                            0.0_DFP, 3.0_DFP]), &
          "Add: nodal values of one dof")
END BLOCK

! Test 4: dof 2 of a DOF_FMT vector added to dof 1 of a NODES_FMT vector
BLOCK
  TYPE(RealVector_) :: other
  CALL Initiate(obj=other, dofobj=dofDOF)
  other%val = [1.0_DFP, 2.0_DFP, 3.0_DFP, 10.0_DFP, 20.0_DFP, 30.0_DFP]
  vec%val = 0.0_DFP
  CALL Add(obj1=vec, dofobj1=nodesDOF, idof1=1_I4B, obj2=other, &
           dofobj2=dofDOF, idof2=2_I4B, scale=-1.0_DFP)
  CALL OK(ALL(vec%val .EQ. [-10.0_DFP, 0.0_DFP, -20.0_DFP, 0.0_DFP, &
                            -30.0_DFP, 0.0_DFP]), &
          "Add: one dof of another vector")
  DEALLOCATE (other%val)
END BLOCK

DEALLOCATE (vec%val)
CALL DOF_Deallocate(nodesDOF)
CALL DOF_Deallocate(dofDOF)
END PROGRAM main

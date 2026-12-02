!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Add on one degree of freedom of a list of nodes
!
! The DOF_ object has a vector variable V (two space components) and
! a scalar variable P on three nodes. The global dofs are Vx = 1,
! Vy = 2 and P = 3. In NODES_FMT the vector is
! [Vx1, Vy1, P1, Vx2, Vy2, P2, Vx3, Vy3, P3].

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
REAL(DFP) :: expected(9)

CALL DOF_Initiate(obj=dofobj, tNodes=[3_I4B, 3_I4B], names=["V", "P"], &
                  spacecompo=[2_I4B, -1_I4B], timecompo=[1_I4B, 1_I4B], &
                  storagefmt=NODES_FMT)
CALL Initiate(obj=vec, dofobj=dofobj)

! Test 1: array VALUE added to global dof 2 (Vy) of nodes 1 and 3
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofobj, nodenum=[1_I4B, 3_I4B], &
           VALUE=[1.0_DFP, 2.0_DFP], scale=1.0_DFP, idof=2_I4B)
  expected = 0.0_DFP
  expected(2) = 1.0_DFP
  expected(8) = 2.0_DFP
  CALL OK(ALL(vec%val .EQ. expected), "Add: idof, array VALUE")
END BLOCK

! Test 2: scalar VALUE added to global dof 3 (P) of all nodes
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofobj, nodenum=[1_I4B, 2_I4B, 3_I4B], &
           VALUE=4.0_DFP, scale=0.5_DFP, idof=3_I4B)
  expected = 0.0_DFP
  expected([3, 6, 9]) = 2.0_DFP
  CALL OK(ALL(vec%val .EQ. expected), "Add: idof, scalar VALUE")
END BLOCK

! Test 3: array VALUE added to local dof 1 of variable 2 (P)
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofobj, nodenum=[2_I4B], VALUE=[3.0_DFP], &
           scale=2.0_DFP, ivar=2_I4B, idof=1_I4B)
  expected = 0.0_DFP
  expected(6) = 6.0_DFP
  CALL OK(ALL(vec%val .EQ. expected), "Add: ivar, idof, array VALUE")
END BLOCK

! Test 4: scalar VALUE added to local dof 1 of variable 1 (Vx)
BLOCK
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofobj, nodenum=[1_I4B, 2_I4B], &
           VALUE=1.0_DFP, scale=-1.0_DFP, ivar=1_I4B, idof=1_I4B)
  expected = 0.0_DFP
  expected([1, 4]) = -1.0_DFP
  CALL OK(ALL(vec%val .EQ. expected), "Add: ivar, idof, scalar VALUE")
END BLOCK

! Test 5: idof in DOF_FMT; the vector is
! [Vx1, Vx2, Vx3, Vy1, Vy2, Vy3, P1, P2, P3]
BLOCK
  TYPE(DOF_) :: dofFmt
  CALL DOF_Initiate(obj=dofFmt, tNodes=[3_I4B, 3_I4B], &
                    names=["V", "P"], spacecompo=[2_I4B, -1_I4B], &
                    timecompo=[1_I4B, 1_I4B], storagefmt=DOF_FMT)
  vec%val = 0.0_DFP
  CALL Add(obj=vec, dofobj=dofFmt, nodenum=[1_I4B, 3_I4B], &
           VALUE=[1.0_DFP, 2.0_DFP], scale=1.0_DFP, idof=2_I4B)
  expected = 0.0_DFP
  expected(4) = 1.0_DFP
  expected(6) = 2.0_DFP
  CALL OK(ALL(vec%val .EQ. expected), "Add: idof, DOF_FMT")
  CALL DOF_Deallocate(dofFmt)
END BLOCK

DEALLOCATE (vec%val)
CALL DOF_Deallocate(dofobj)
END PROGRAM main

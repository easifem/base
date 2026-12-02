!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Set of one degree of freedom at given nodes
! (obj_Set10, obj_Set11, obj_Set21, obj_Set12, obj_Set13, obj_Set22)
!
! The DOF object has two variables on 3 nodes, stored in DOF_FMT:
! "V" with 2 space components (global dofs 1 and 2) and
! "P" a scalar (global dof 3).
! The entry of node n and global dof g is (g-1)*3+n.

PROGRAM main
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE DOF_Method, ONLY: DOF_Deallocate => DEALLOCATE
USE DOF_Method, ONLY: DOF_Initiate => Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: DEALLOCATE
USE RealVector_Method, ONLY: Initiate
USE RealVector_Method, ONLY: Set
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(RealVector_) :: obj
TYPE(DOF_) :: dofobj

CALL DOF_Initiate(obj=dofobj, tNodes=[3_I4B, 3_I4B], names=["V", "P"], &
                  spacecompo=[2_I4B, -1_I4B], timecompo=[1_I4B, 1_I4B], &
                  storagefmt=FMT_DOF)
CALL Initiate(obj, 9_I4B)

! Test 1: obj_Set10, global dof 2 at nodes 1 and 3 from a vector
BLOCK
  REAL(DFP) :: expected(9)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([4, 6]) = [1.0_DFP, 3.0_DFP]
  CALL Set(obj, dofobj, nodenum=[1_I4B, 3_I4B], &
           VALUE=[1.0_DFP, 3.0_DFP], idof=2_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set10: global dof")
END BLOCK

! Test 2: obj_Set11, global dof 3 at all nodes to a scalar
BLOCK
  REAL(DFP) :: expected(9)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected(7:9) = 7.0_DFP
  CALL Set(obj, dofobj, nodenum=[1_I4B, 2_I4B, 3_I4B], VALUE=7.0_DFP, &
           idof=3_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set11: global dof")
END BLOCK

! Test 3: obj_Set21, global dof 1 at node 2
BLOCK
  REAL(DFP) :: expected(9)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected(2) = 5.0_DFP
  CALL Set(obj, dofobj, nodenum=2_I4B, VALUE=5.0_DFP, idof=1_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set21: global dof")
END BLOCK

! Test 4: obj_Set12, dof 1 of variable 2 (P) at nodes 2 and 3
BLOCK
  REAL(DFP) :: expected(9)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([8, 9]) = [20.0_DFP, 30.0_DFP]
  CALL Set(obj, dofobj, nodenum=[2_I4B, 3_I4B], &
           VALUE=[20.0_DFP, 30.0_DFP], ivar=2_I4B, idof=1_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set12: ivar, idof")
END BLOCK

! Test 5: obj_Set13, dof 2 of variable 1 (V) at nodes 1 and 2
BLOCK
  REAL(DFP) :: expected(9)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([4, 5]) = 4.0_DFP
  CALL Set(obj, dofobj, nodenum=[1_I4B, 2_I4B], VALUE=4.0_DFP, &
           ivar=1_I4B, idof=2_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set13: ivar, idof")
END BLOCK

! Test 6: obj_Set22, dof 1 of variable 2 (P) at node 3
BLOCK
  REAL(DFP) :: expected(9)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected(9) = 6.0_DFP
  CALL Set(obj, dofobj, nodenum=3_I4B, VALUE=6.0_DFP, ivar=2_I4B, &
           idof=1_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set22: ivar, idof")
END BLOCK

CALL DEALLOCATE(obj)
CALL DOF_Deallocate(dofobj)
END PROGRAM main

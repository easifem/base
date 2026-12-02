!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Set by space and time components
! (obj_Set14 to obj_Set19 and obj_Set23 to obj_Set25)
!
! The DOF object has one variable "U" with 2 space components and
! 2 time components on 3 nodes, stored in DOF_FMT.
! The global dof of (space s, time t) is g = s+(t-1)*2.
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

CALL DOF_Initiate(obj=dofobj, tNodes=[3_I4B], names=["U"], &
                  spacecompo=[2_I4B], timecompo=[2_I4B], &
                  storagefmt=FMT_DOF)
CALL Initiate(obj, 12_I4B)

! Test 1: obj_Set14, (s=2, t=1) at nodes 1 and 2 from a vector
BLOCK
  REAL(DFP) :: expected(12)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([4, 5]) = [1.0_DFP, 2.0_DFP]
  CALL Set(obj, dofobj, nodenum=[1_I4B, 2_I4B], &
           VALUE=[1.0_DFP, 2.0_DFP], ivar=1_I4B, spacecompo=2_I4B, &
           timecompo=1_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set14")
END BLOCK

! Test 2: obj_Set15, (s=1, t=2) at all nodes to a scalar
BLOCK
  REAL(DFP) :: expected(12)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected(7:9) = 9.0_DFP
  CALL Set(obj, dofobj, nodenum=[1_I4B, 2_I4B, 3_I4B], VALUE=9.0_DFP, &
           ivar=1_I4B, spacecompo=1_I4B, timecompo=2_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set15")
END BLOCK

! Test 3: obj_Set23, (s=2, t=2) at node 2
BLOCK
  REAL(DFP) :: expected(12)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected(11) = 5.0_DFP
  CALL Set(obj, dofobj, nodenum=2_I4B, VALUE=5.0_DFP, ivar=1_I4B, &
           spacecompo=2_I4B, timecompo=2_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set23")
END BLOCK

! Test 4: obj_Set16, s=1 and t=[1,2] at nodes 1 and 3.
! VALUE is node by node: [n1t1, n1t2, n3t1, n3t2]
BLOCK
  REAL(DFP) :: expected(12)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([1, 7, 3, 9]) = [11.0_DFP, 12.0_DFP, 31.0_DFP, 32.0_DFP]
  CALL Set(obj, dofobj, nodenum=[1_I4B, 3_I4B], &
           VALUE=[11.0_DFP, 12.0_DFP, 31.0_DFP, 32.0_DFP], &
           ivar=1_I4B, spacecompo=1_I4B, timecompo=[1_I4B, 2_I4B])
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set16: two nodes, two time components")
END BLOCK

! Test 5: obj_Set16, one time component
BLOCK
  REAL(DFP) :: expected(12)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([10, 11]) = [1.0_DFP, 2.0_DFP]
  CALL Set(obj, dofobj, nodenum=[1_I4B, 2_I4B], &
           VALUE=[1.0_DFP, 2.0_DFP], ivar=1_I4B, spacecompo=2_I4B, &
           timecompo=[2_I4B])
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set16: one time component")
END BLOCK

! Test 6: obj_Set17, s=2 and t=[1,2] at node 2 to a scalar
BLOCK
  REAL(DFP) :: expected(12)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([5, 11]) = 3.0_DFP
  CALL Set(obj, dofobj, nodenum=[2_I4B], VALUE=3.0_DFP, ivar=1_I4B, &
           spacecompo=2_I4B, timecompo=[1_I4B, 2_I4B])
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set17")
END BLOCK

! Test 7: obj_Set24, s=1 and t=[1,2] at node 3
BLOCK
  REAL(DFP) :: expected(12)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([3, 9]) = 8.0_DFP
  CALL Set(obj, dofobj, nodenum=3_I4B, VALUE=8.0_DFP, ivar=1_I4B, &
           spacecompo=1_I4B, timecompo=[1_I4B, 2_I4B])
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set24")
END BLOCK

! Test 8: obj_Set18, s=[1,2] and t=2 at nodes 1 and 2.
! VALUE is node by node: [n1s1, n1s2, n2s1, n2s2]
BLOCK
  REAL(DFP) :: expected(12)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([7, 10, 8, 11]) = [11.0_DFP, 12.0_DFP, 21.0_DFP, 22.0_DFP]
  CALL Set(obj, dofobj, nodenum=[1_I4B, 2_I4B], &
           VALUE=[11.0_DFP, 12.0_DFP, 21.0_DFP, 22.0_DFP], &
           ivar=1_I4B, spacecompo=[1_I4B, 2_I4B], timecompo=2_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set18: two nodes, two space components")
END BLOCK

! Test 9: obj_Set19, s=[1,2] and t=1 at node 3 to a scalar
BLOCK
  REAL(DFP) :: expected(12)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([3, 6]) = 4.0_DFP
  CALL Set(obj, dofobj, nodenum=[3_I4B], VALUE=4.0_DFP, ivar=1_I4B, &
           spacecompo=[1_I4B, 2_I4B], timecompo=1_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set19")
END BLOCK

! Test 10: obj_Set25, s=[1,2] and t=2 at node 1
BLOCK
  REAL(DFP) :: expected(12)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected([7, 10]) = 2.0_DFP
  CALL Set(obj, dofobj, nodenum=1_I4B, VALUE=2.0_DFP, ivar=1_I4B, &
           spacecompo=[1_I4B, 2_I4B], timecompo=2_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set25")
END BLOCK

CALL DEALLOCATE(obj)
CALL DOF_Deallocate(dofobj)
END PROGRAM main

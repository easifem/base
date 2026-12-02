!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Set of whole degrees of freedom
! (obj_Set27, obj_Set28 and obj_Set29)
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

! Test 1: obj_Set27, DOF_FMT, column idof of VALUE gives dof idof
BLOCK
  REAL(DFP) :: v(4, 2), expected(8)
  INTEGER(I4B) :: ii
  CALL Set(obj, 0.0_DFP)
  v = RESHAPE([(REAL(ii, DFP), ii=1, 8)], [4, 2])
  expected = [(REAL(ii, DFP), ii=1, 8)]
  CALL Set(obj, dofobj, v)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set27: DOF_FMT")
END BLOCK

! Test 2: obj_Set27, NODES_FMT
BLOCK
  REAL(DFP) :: v(4, 2), expected(8)
  INTEGER(I4B) :: ii
  CALL Set(obj, 0.0_DFP)
  v = RESHAPE([(REAL(ii, DFP), ii=1, 8)], [4, 2])
  expected = [1.0_DFP, 5.0_DFP, 2.0_DFP, 6.0_DFP, &
              3.0_DFP, 7.0_DFP, 4.0_DFP, 8.0_DFP]
  CALL Set(obj, dofnodes, v)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set27: NODES_FMT")
END BLOCK

! Test 3: obj_Set28, DOF_FMT, set all nodal values of dof 2
BLOCK
  REAL(DFP) :: expected(8)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected(5:8) = [10.0_DFP, 20.0_DFP, 30.0_DFP, 40.0_DFP]
  CALL Set(obj, dofobj, VALUE=[10.0_DFP, 20.0_DFP, 30.0_DFP, &
                               40.0_DFP], idof=2_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set28: DOF_FMT")
END BLOCK

! Test 4: obj_Set28, NODES_FMT, set all nodal values of dof 2
BLOCK
  REAL(DFP) :: expected(8)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected(2:8:2) = [10.0_DFP, 20.0_DFP, 30.0_DFP, 40.0_DFP]
  CALL Set(obj, dofnodes, VALUE=[10.0_DFP, 20.0_DFP, 30.0_DFP, &
                                 40.0_DFP], idof=2_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), "Set28: NODES_FMT")
END BLOCK

! Test 5: obj_Set29, copy dof 2 of a NODES_FMT vector into dof 1 of
! a DOF_FMT vector
BLOCK
  TYPE(RealVector_) :: obj2
  REAL(DFP) :: expected(8)
  INTEGER(I4B) :: ii
  CALL Set(obj, 0.0_DFP)
  CALL Initiate(obj2, 8_I4B)
  CALL Set(obj2, [(REAL(ii, DFP), ii=1, 8)])
  expected = 0.0_DFP
  expected(1:4) = [2.0_DFP, 4.0_DFP, 6.0_DFP, 8.0_DFP]
  CALL Set(obj1=obj, dofobj1=dofobj, idof1=1_I4B, obj2=obj2, &
           dofobj2=dofnodes, idof2=2_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set29: NODES_FMT to DOF_FMT")
  CALL DEALLOCATE(obj2)
END BLOCK

CALL DEALLOCATE(obj)
CALL DOF_Deallocate(dofobj)
CALL DOF_Deallocate(dofnodes)
END PROGRAM main

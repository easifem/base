!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing that Set with a range writes only inside the range
! (obj_Set7, obj_Set27 and obj_Set28)
!
! VALUE may be longer than the range istart:iend:stride. Only the
! first entries of VALUE, one per entry of the range, are used.
! The DOF objects have one variable "U" with 2 components on 4 nodes.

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

! Test 1: obj_Set7, VALUE longer than the range 1:3:2
BLOCK
  REAL(DFP) :: expected(5)
  CALL Initiate(obj, 5_I4B)
  CALL Set(obj, 0.0_DFP)
  expected = [1.0_DFP, 0.0_DFP, 2.0_DFP, 0.0_DFP, 0.0_DFP]
  CALL Set(obj, istart=1_I4B, iend=3_I4B, stride=2_I4B, &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP])
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set7: VALUE longer than the range")
  CALL DEALLOCATE(obj)
END BLOCK

! Test 2: obj_Set7, VALUE longer than a negative-stride range 5:3:-2
BLOCK
  REAL(DFP) :: expected(5)
  CALL Initiate(obj, 5_I4B)
  CALL Set(obj, 0.0_DFP)
  expected = [0.0_DFP, 0.0_DFP, 2.0_DFP, 0.0_DFP, 1.0_DFP]
  CALL Set(obj, istart=5_I4B, iend=3_I4B, stride=-2_I4B, &
           VALUE=[1.0_DFP, 2.0_DFP, 3.0_DFP])
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set7: VALUE longer than a negative-stride range")
  CALL DEALLOCATE(obj)
END BLOCK

! Test 3: obj_Set7, empty range, obj does not change
BLOCK
  CALL Initiate(obj, 5_I4B)
  CALL Set(obj, 0.0_DFP)
  CALL Set(obj, istart=3_I4B, iend=2_I4B, stride=1_I4B, &
           VALUE=[1.0_DFP, 2.0_DFP])
  CALL OK(ALL(ABS(obj%val) .LT. tol), "Set7: empty range")
  CALL DEALLOCATE(obj)
END BLOCK

! Test 4: obj_Set28, DOF_FMT, five values for four nodes of dof 1;
! dof 2 must not change
BLOCK
  REAL(DFP) :: expected(8)
  CALL Initiate(obj, 8_I4B)
  CALL Set(obj, 0.0_DFP)
  expected = 0.0_DFP
  expected(1:4) = [10.0_DFP, 20.0_DFP, 30.0_DFP, 40.0_DFP]
  CALL Set(obj, dofobj, VALUE=[10.0_DFP, 20.0_DFP, 30.0_DFP, &
                               40.0_DFP, 50.0_DFP], idof=1_I4B)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set28: DOF_FMT, extra value is not used")
  CALL DEALLOCATE(obj)
END BLOCK

! Test 5: obj_Set27, NODES_FMT, five rows for four nodes;
! the extra row must not be written past the end of obj
BLOCK
  REAL(DFP) :: v(5, 2), expected(8)
  INTEGER(I4B) :: ii
  CALL Initiate(obj, 8_I4B)
  CALL Set(obj, 0.0_DFP)
  v = RESHAPE([(REAL(ii, DFP), ii=1, 10)], [5, 2])
  expected = [1.0_DFP, 6.0_DFP, 2.0_DFP, 7.0_DFP, &
              3.0_DFP, 8.0_DFP, 4.0_DFP, 9.0_DFP]
  CALL Set(obj, dofnodes, v)
  CALL OK(ALL(ABS(obj%val - expected) .LT. tol), &
          "Set27: NODES_FMT, extra row is not used")
  CALL DEALLOCATE(obj)
END BLOCK

CALL DOF_Deallocate(dofobj)
CALL DOF_Deallocate(dofnodes)
END PROGRAM main

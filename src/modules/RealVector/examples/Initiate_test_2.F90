!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Initiate of RealVector_ from a DOF_ object
!
! The DOF_ object has two physical variables:
! U with 2 space components on 4 nodes, and P (scalar) on 3 nodes.
! So there are 3 degrees of freedom and 4 + 4 + 3 = 11 values.

PROGRAM main
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: Initiate
USE RealVector_Method, ONLY: Size
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: dofobj

CALL Initiate(obj=dofobj, tNodes=[4_I4B, 3_I4B], names=["U", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[1_I4B, 1_I4B], &
              storagefmt=FMT_NODES)

! Test 1: Initiate(obj, dofobj) gives a zero vector of all the values
BLOCK
  TYPE(RealVector_) :: obj
  CALL Initiate(obj=obj, dofobj=dofobj)
  CALL OK(Size(obj) .EQ. 11, "Initiate(dofobj): Size")
  CALL OK(ALL(obj%val .EQ. 0.0_DFP), "Initiate(dofobj): values are zero")
END BLOCK

! Test 2: Initiate(obj(:), dofobj) gives one vector per degree of freedom
BLOCK
  TYPE(RealVector_), ALLOCATABLE :: obj(:)
  CALL Initiate(obj=obj, dofobj=dofobj)
  CALL OK(SIZE(obj) .EQ. 3, "Initiate(obj(:), dofobj): SIZE(obj)")
  CALL OK(Size(obj(1)) .EQ. 4, "Initiate(obj(:), dofobj): U_x nodes")
  CALL OK(Size(obj(2)) .EQ. 4, "Initiate(obj(:), dofobj): U_y nodes")
  CALL OK(Size(obj(3)) .EQ. 3, "Initiate(obj(:), dofobj): P nodes")
  CALL OK(ALL(obj(3)%val .EQ. 0.0_DFP), &
          "Initiate(obj(:), dofobj): values are zero")
END BLOCK

CALL DEALLOCATE(dofobj)

END PROGRAM main

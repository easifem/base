!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing GetValue that returns a 2D array of nodal values
!
! The vector has one 2D vector U (idof 1, 2) on 3 nodes.
! Entry (idof, node) holds 10*idof + node.
! GetValue(obj, dofobj, idof, VALUE, force3D) returns VALUE(i, k),
! the value of idof(i) at node k.

PROGRAM main
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: NODES_FMT
USE RealVector_Method, ONLY: GetValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: expected(2, 3) = RESHAPE( &
                        [11.0_DFP, 21.0_DFP, 12.0_DFP, 22.0_DFP, &
                         13.0_DFP, 23.0_DFP], [2, 3])
TYPE(DOF_) :: dofobj, dofnodes
TYPE(RealVector_) :: obj, objnodes

CALL Initiate(obj=dofobj, tNodes=[3], names=["U"], spacecompo=[2], &
              timecompo=[1], storagefmt=DOF_FMT)
CALL Initiate(obj=dofnodes, tNodes=[3], names=["U"], spacecompo=[2], &
              timecompo=[1], storagefmt=NODES_FMT)

obj%val = [11.0_DFP, 12.0_DFP, 13.0_DFP, 21.0_DFP, 22.0_DFP, 23.0_DFP]
objnodes%val = [11.0_DFP, 21.0_DFP, 12.0_DFP, 22.0_DFP, 13.0_DFP, &
                23.0_DFP]

! Test 1: obj in DOF_FMT
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  CALL GetValue(obj=obj, dofobj=dofobj, idof=[1, 2], VALUE=ans)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 3]), "GetValue: DOF_FMT obj, shape")
  CALL OK(ALL(ABS(ans - expected) .LT. tol), &
          "GetValue: DOF_FMT obj, values")
END BLOCK

! Test 2: obj in NODES_FMT
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  CALL GetValue(obj=objnodes, dofobj=dofnodes, idof=[1, 2], VALUE=ans)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 3]), "GetValue: NODES_FMT obj, shape")
  CALL OK(ALL(ABS(ans - expected) .LT. tol), &
          "GetValue: NODES_FMT obj, values")
END BLOCK

! Test 3: one idof gives one row
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  CALL GetValue(obj=obj, dofobj=dofobj, idof=[2], VALUE=ans)
  CALL OK(ALL(SHAPE(ans) .EQ. [1, 3]), "GetValue: one idof, shape")
  CALL OK(ALL(ABS(ans(1, :) - expected(2, :)) .LT. tol), &
          "GetValue: one idof, values")
END BLOCK

! Test 4: force3D=.TRUE. adds a third row of zeros
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  CALL GetValue(obj=obj, dofobj=dofobj, idof=[1, 2], VALUE=ans, &
                force3D=.TRUE.)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 3]), "GetValue: force3D, shape")
  CALL OK(ALL(ABS(ans(1:2, :) - expected) .LT. tol), &
          "GetValue: force3D, values")
  CALL OK(ALL(ABS(ans(3, :)) .LT. tol), "GetValue: force3D, third row")
END BLOCK

! Test 5: force3D=.FALSE. keeps two rows
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  CALL GetValue(obj=obj, dofobj=dofobj, idof=[1, 2], VALUE=ans, &
                force3D=.FALSE.)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 3]), "GetValue: force3D false, shape")
END BLOCK

DEALLOCATE (obj%val, objnodes%val)

END PROGRAM main

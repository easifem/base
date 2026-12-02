!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing GetValue for some degrees of freedom at some nodes
!
! The vector has a scalar P (idof 1) and a 2D vector U (idof 2, 3)
! on 3 nodes. Entry (idof, node) holds 10*idof + node.
! We take idof = [1, 3] at nodes [3, 1].
! - DOF_FMT result: all nodes of idof 1, then all nodes of idof 3.
! - NODES_FMT result: all idof of node 3, then all idof of node 1.
! The result does not depend on the storage format of obj.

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
REAL(DFP), PARAMETER :: dofAns(4) = [13.0_DFP, 11.0_DFP, &
                                     33.0_DFP, 31.0_DFP]
REAL(DFP), PARAMETER :: nodesAns(4) = [13.0_DFP, 33.0_DFP, &
                                       11.0_DFP, 31.0_DFP]
TYPE(DOF_) :: dofobj, dofnodes
TYPE(RealVector_) :: obj, objnodes

CALL Initiate(obj=dofobj, tNodes=[3, 3], names=["P", "U"], &
              spacecompo=[-1, 2], timecompo=[1, 1], storagefmt=DOF_FMT)
CALL Initiate(obj=dofnodes, tNodes=[3, 3], names=["P", "U"], &
              spacecompo=[-1, 2], timecompo=[1, 1], storagefmt=NODES_FMT)

obj%val = [11.0_DFP, 12.0_DFP, 13.0_DFP, &
           21.0_DFP, 22.0_DFP, 23.0_DFP, &
           31.0_DFP, 32.0_DFP, 33.0_DFP]
objnodes%val = [11.0_DFP, 21.0_DFP, 31.0_DFP, &
                12.0_DFP, 22.0_DFP, 32.0_DFP, &
                13.0_DFP, 23.0_DFP, 33.0_DFP]

! Test 1: obj in DOF_FMT, result in DOF_FMT
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)
  CALL GetValue(obj=obj, dofobj=dofobj, idof=[1, 3], VALUE=ans, &
                storageFMT=DOF_FMT, nodenum=[3, 1])
  CALL OK(SIZE(ans) .EQ. 4, "GetValue: DOF_FMT obj, DOF_FMT, size")
  CALL OK(ALL(ABS(ans - dofAns) .LT. tol), &
          "GetValue: DOF_FMT obj, DOF_FMT, values")
END BLOCK

! Test 2: obj in DOF_FMT, result in NODES_FMT
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)
  CALL GetValue(obj=obj, dofobj=dofobj, idof=[1, 3], VALUE=ans, &
                storageFMT=NODES_FMT, nodenum=[3, 1])
  CALL OK(ALL(ABS(ans - nodesAns) .LT. tol), &
          "GetValue: DOF_FMT obj, NODES_FMT")
END BLOCK

! Test 3: obj in NODES_FMT, result in DOF_FMT
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)
  CALL GetValue(obj=objnodes, dofobj=dofnodes, idof=[1, 3], VALUE=ans, &
                storageFMT=DOF_FMT, nodenum=[3, 1])
  CALL OK(ALL(ABS(ans - dofAns) .LT. tol), &
          "GetValue: NODES_FMT obj, DOF_FMT")
END BLOCK

! Test 4: obj in NODES_FMT, result in NODES_FMT
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)
  CALL GetValue(obj=objnodes, dofobj=dofnodes, idof=[1, 3], VALUE=ans, &
                storageFMT=NODES_FMT, nodenum=[3, 1])
  CALL OK(ALL(ABS(ans - nodesAns) .LT. tol), &
          "GetValue: NODES_FMT obj, NODES_FMT")
END BLOCK

! Test 5: without storageFMT the result follows the storage of dofobj
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)
  CALL GetValue(obj=obj, dofobj=dofobj, idof=[1, 3], VALUE=ans, &
                nodenum=[3, 1])
  CALL OK(SIZE(ans) .EQ. 4, "GetValue: no storageFMT, size")
  CALL OK(ALL(ABS(ans - dofAns) .LT. tol), &
          "GetValue: no storageFMT, DOF_FMT obj")
  CALL GetValue(obj=objnodes, dofobj=dofnodes, idof=[1, 3], VALUE=ans, &
                nodenum=[3, 1])
  CALL OK(ALL(ABS(ans - nodesAns) .LT. tol), &
          "GetValue: no storageFMT, NODES_FMT obj")
END BLOCK

DEALLOCATE (obj%val, objnodes%val)

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing GetValue for some degrees of freedom at all nodes
!
! The vector has a scalar P (idof 1) and a 2D vector U (idof 2, 3)
! on 3 nodes. Entry (idof, node) holds 10*idof + node.
! We take idof = [1, 3] at all nodes.
! - DOF_FMT result: all nodes of idof 1, then all nodes of idof 3.
! - NODES_FMT result: idof 1 and 3 of node 1, then of node 2, ...
! Without storageFMT the result follows the storage of dofobj.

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
REAL(DFP), PARAMETER :: dofAns(6) = [11.0_DFP, 12.0_DFP, 13.0_DFP, &
                                     31.0_DFP, 32.0_DFP, 33.0_DFP]
REAL(DFP), PARAMETER :: nodesAns(6) = [11.0_DFP, 31.0_DFP, 12.0_DFP, &
                                       32.0_DFP, 13.0_DFP, 33.0_DFP]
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

! Test 1: obj in DOF_FMT, result in NODES_FMT
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)
  CALL GetValue(obj=obj, dofobj=dofobj, idof=[1, 3], VALUE=ans, &
                storageFMT=NODES_FMT)
  CALL OK(SIZE(ans) .EQ. 6, "GetValue: DOF_FMT obj, NODES_FMT, size")
  CALL OK(ALL(ABS(ans - nodesAns) .LT. tol), &
          "GetValue: DOF_FMT obj, NODES_FMT, values")
END BLOCK

! Test 2: obj in NODES_FMT, result in DOF_FMT
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)
  CALL GetValue(obj=objnodes, dofobj=dofnodes, idof=[1, 3], VALUE=ans, &
                storageFMT=DOF_FMT)
  CALL OK(ALL(ABS(ans - dofAns) .LT. tol), &
          "GetValue: NODES_FMT obj, DOF_FMT")
END BLOCK

! Test 3: obj in NODES_FMT, result in NODES_FMT
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)
  CALL GetValue(obj=objnodes, dofobj=dofnodes, idof=[1, 3], VALUE=ans, &
                storageFMT=NODES_FMT)
  CALL OK(ALL(ABS(ans - nodesAns) .LT. tol), &
          "GetValue: NODES_FMT obj, NODES_FMT")
END BLOCK

! Test 4: no storageFMT, obj in NODES_FMT
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)
  CALL GetValue(obj=objnodes, dofobj=dofnodes, idof=[1, 3], VALUE=ans)
  CALL OK(SIZE(ans) .EQ. 6, "GetValue: no storageFMT, NODES_FMT, size")
  CALL OK(ALL(ABS(ans - nodesAns) .LT. tol), &
          "GetValue: no storageFMT, NODES_FMT, values")
END BLOCK

! Test 5: obj in DOF_FMT, result in DOF_FMT
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)
  CALL GetValue(obj=obj, dofobj=dofobj, idof=[1, 3], VALUE=ans, &
                storageFMT=DOF_FMT)
  CALL OK(ALL(ABS(ans - dofAns) .LT. tol), &
          "GetValue: DOF_FMT obj, DOF_FMT")
END BLOCK

! Test 6: no storageFMT, obj in DOF_FMT
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)
  CALL GetValue(obj=obj, dofobj=dofobj, idof=[1, 3], VALUE=ans)
  CALL OK(ALL(ABS(ans - dofAns) .LT. tol), &
          "GetValue: no storageFMT, DOF_FMT")
END BLOCK

DEALLOCATE (obj%val, objnodes%val)

END PROGRAM main

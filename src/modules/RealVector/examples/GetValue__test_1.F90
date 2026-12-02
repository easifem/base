!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing GetValue_ for some degrees of freedom at some nodes
!
! GetValue_ does not allocate VALUE. It writes tsize entries.
! The vector has a scalar P (idof 1) and a 2D vector U (idof 2, 3)
! on 3 nodes. Entry (idof, node) holds 10*idof + node.
! We take idof = [1, 3] at nodes [3, 1].
! - DOF_FMT result: all nodes of idof 1, then all nodes of idof 3.
! - NODES_FMT result: all idof of node 3, then all idof of node 1.

PROGRAM main
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: NODES_FMT
USE RealVector_Method, ONLY: GetValue_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: dofAns(4) = [13.0_DFP, 11.0_DFP, &
                                     33.0_DFP, 31.0_DFP]
REAL(DFP), PARAMETER :: nodesAns(4) = [13.0_DFP, 33.0_DFP, &
                                       11.0_DFP, 31.0_DFP]
TYPE(DOF_) :: dofobj, dofnodes
TYPE(RealVector_) :: obj, objnodes
REAL(DFP) :: ans(10)
INTEGER(I4B) :: tsize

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
  ans = 0.0_DFP
  CALL GetValue_(obj=obj, dofobj=dofobj, idof=[1, 3], VALUE=ans, &
                 tsize=tsize, storageFMT=DOF_FMT, nodenum=[3, 1])
  CALL OK(tsize .EQ. 4, "GetValue_: DOF_FMT obj, DOF_FMT, tsize")
  CALL OK(ALL(ABS(ans(1:4) - dofAns) .LT. tol), &
          "GetValue_: DOF_FMT obj, DOF_FMT, values")
END BLOCK

! Test 2: obj in DOF_FMT, result in NODES_FMT
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=obj, dofobj=dofobj, idof=[1, 3], VALUE=ans, &
                 tsize=tsize, storageFMT=NODES_FMT, nodenum=[3, 1])
  CALL OK(ALL(ABS(ans(1:4) - nodesAns) .LT. tol), &
          "GetValue_: DOF_FMT obj, NODES_FMT")
END BLOCK

! Test 3: obj in NODES_FMT, result in DOF_FMT and NODES_FMT
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=objnodes, dofobj=dofnodes, idof=[1, 3], VALUE=ans, &
                 tsize=tsize, storageFMT=DOF_FMT, nodenum=[3, 1])
  CALL OK(ALL(ABS(ans(1:4) - dofAns) .LT. tol), &
          "GetValue_: NODES_FMT obj, DOF_FMT")
  CALL GetValue_(obj=objnodes, dofobj=dofnodes, idof=[1, 3], VALUE=ans, &
                 tsize=tsize, storageFMT=NODES_FMT, nodenum=[3, 1])
  CALL OK(ALL(ABS(ans(1:4) - nodesAns) .LT. tol), &
          "GetValue_: NODES_FMT obj, NODES_FMT")
END BLOCK

! Test 4: without storageFMT the result follows the storage of dofobj
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=obj, dofobj=dofobj, idof=[1, 3], VALUE=ans, &
                 tsize=tsize, nodenum=[3, 1])
  CALL OK(tsize .EQ. 4, "GetValue_: no storageFMT, tsize")
  CALL OK(ALL(ABS(ans(1:4) - dofAns) .LT. tol), &
          "GetValue_: no storageFMT, DOF_FMT obj")
  CALL GetValue_(obj=objnodes, dofobj=dofnodes, idof=[1, 3], VALUE=ans, &
                 tsize=tsize, nodenum=[3, 1])
  CALL OK(ALL(ABS(ans(1:4) - nodesAns) .LT. tol), &
          "GetValue_: no storageFMT, NODES_FMT obj")
END BLOCK

! Test 5: entries after tsize are not touched
BLOCK
  ans = -1.0_DFP
  CALL GetValue_(obj=obj, dofobj=dofobj, idof=[1, 3], VALUE=ans, &
                 tsize=tsize, nodenum=[3, 1])
  CALL OK(ALL(ABS(ans(5:) + 1.0_DFP) .LT. tol), &
          "GetValue_: entries after tsize unchanged")
END BLOCK

DEALLOCATE (obj%val, objnodes%val)

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing GetValue_ that returns a 2D array of nodal values
!
! GetValue_ does not allocate VALUE. It writes VALUE(1:nrow, 1:ncol).
! The vector has a scalar P (idof 1) and a 2D vector U (idof 2, 3)
! on 3 nodes. Entry (idof, node) holds 10*idof + node.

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
! row 1 is idof 2, row 2 is idof 3, column k is node k
REAL(DFP), PARAMETER :: uRows(2, 3) = RESHAPE( &
                        [21.0_DFP, 31.0_DFP, 22.0_DFP, 32.0_DFP, &
                         23.0_DFP, 33.0_DFP], [2, 3])
! row 1 is idof 1, row 2 is idof 3, column k is node k
REAL(DFP), PARAMETER :: pRows(2, 3) = RESHAPE( &
                        [11.0_DFP, 31.0_DFP, 12.0_DFP, 32.0_DFP, &
                         13.0_DFP, 33.0_DFP], [2, 3])
TYPE(DOF_) :: dofobj, dofnodes
TYPE(RealVector_) :: obj, objnodes
REAL(DFP) :: ans(4, 4)
INTEGER(I4B) :: nrow, ncol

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

! Test 1: row i is idof(i), column k is node k
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=obj, dofobj=dofobj, idof=[2, 3], VALUE=ans, &
                 nrow=nrow, ncol=ncol)
  CALL OK(ALL([nrow, ncol] .EQ. [2, 3]), "GetValue_: idof rows, shape")
  CALL OK(isSame(ans(1:2, 1:3), uRows), "GetValue_: idof rows, DOF_FMT")
  ans = 0.0_DFP
  CALL GetValue_(obj=objnodes, dofobj=dofnodes, idof=[2, 3], VALUE=ans, &
                 nrow=nrow, ncol=ncol)
  CALL OK(isSame(ans(1:2, 1:3), uRows), "GetValue_: idof rows, NODES_FMT")
END BLOCK

! Test 2: force3D=.TRUE. gives three rows
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=obj, dofobj=dofobj, idof=[2, 3], VALUE=ans, &
                 nrow=nrow, ncol=ncol, force3D=.TRUE.)
  CALL OK(ALL([nrow, ncol] .EQ. [3, 3]), "GetValue_: force3D, shape")
  CALL OK(ALL(ABS(ans(3, 1:3)) .LT. tol), "GetValue_: force3D, third row")
END BLOCK

! Test 3: some nodes, DOF_FMT gives one column per idof
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=obj, dofobj=dofobj, idof=[1, 3], VALUE=ans, &
                 nrow=nrow, ncol=ncol, storageFMT=DOF_FMT, nodenum=[3, 1])
  CALL OK(ALL([nrow, ncol] .EQ. [2, 2]), &
          "GetValue_: nodes, DOF_FMT, shape")
  CALL OK(isSame(ans(1:2, 1:2), RESHAPE([13.0_DFP, 11.0_DFP, &
                                         33.0_DFP, 31.0_DFP], [2, 2])), &
          "GetValue_: nodes, DOF_FMT, values")
END BLOCK

! Test 4: some nodes, NODES_FMT gives one column per node
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=objnodes, dofobj=dofnodes, idof=[1, 3], VALUE=ans, &
                 nrow=nrow, ncol=ncol, storageFMT=NODES_FMT, nodenum=[3, 1])
  CALL OK(ALL([nrow, ncol] .EQ. [2, 2]), &
          "GetValue_: nodes, NODES_FMT, shape")
  CALL OK(isSame(ans(1:2, 1:2), RESHAPE([13.0_DFP, 33.0_DFP, &
                                         11.0_DFP, 31.0_DFP], [2, 2])), &
          "GetValue_: nodes, NODES_FMT, values")
END BLOCK

! Test 5: all nodes, DOF_FMT gives one column per idof
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=obj, dofobj=dofobj, idof=[1, 3], VALUE=ans, &
                 nrow=nrow, ncol=ncol, storageFMT=DOF_FMT)
  CALL OK(ALL([nrow, ncol] .EQ. [3, 2]), &
          "GetValue_: all nodes, DOF_FMT, shape")
  CALL OK(isSame(ans(1:3, 1:2), TRANSPOSE(pRows)), &
          "GetValue_: all nodes, DOF_FMT, values")
END BLOCK

! Test 6: all nodes, NODES_FMT gives one row per idof
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=objnodes, dofobj=dofnodes, idof=[1, 3], VALUE=ans, &
                 nrow=nrow, ncol=ncol, storageFMT=NODES_FMT)
  CALL OK(ALL([nrow, ncol] .EQ. [2, 3]), &
          "GetValue_: all nodes, NODES_FMT, shape")
  CALL OK(isSame(ans(1:2, 1:3), pRows), &
          "GetValue_: all nodes, NODES_FMT, values")
END BLOCK

DEALLOCATE (obj%val, objnodes%val)

CONTAINS

! Returns true if a and b are equal within tol
PURE FUNCTION isSame(a, b) RESULT(res)
  REAL(DFP), INTENT(IN) :: a(:, :)
  !! computed values
  REAL(DFP), INTENT(IN) :: b(:, :)
  !! expected values, same shape as a
  LOGICAL :: res
  res = ALL(ABS(a - b) .LT. tol)
END FUNCTION isSame

END PROGRAM main

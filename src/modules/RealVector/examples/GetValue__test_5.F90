!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing GetValue_ for all nodes of one degree of freedom
!
! GetValue_ does not allocate VALUE. It writes tsize entries.
! The vector has a scalar P (ivar 1, idof 1) and a 2D vector U
! (ivar 2, global idof 2 and 3) on 3 nodes.
! Entry (global idof, node) holds 10*idof + node.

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

! Test 1: global idof
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=obj, dofobj=dofobj, VALUE=ans, tsize=tsize, idof=3)
  CALL OK(tsize .EQ. 3, "GetValue_: idof, tsize")
  CALL OK(ALL(ABS(ans(1:3) - [31.0_DFP, 32.0_DFP, 33.0_DFP]) .LT. tol), &
          "GetValue_: idof, DOF_FMT")
  CALL GetValue_(obj=objnodes, dofobj=dofnodes, VALUE=ans, tsize=tsize, &
                 idof=3)
  CALL OK(ALL(ABS(ans(1:3) - [31.0_DFP, 32.0_DFP, 33.0_DFP]) .LT. tol), &
          "GetValue_: idof, NODES_FMT")
END BLOCK

! Test 2: physical variable and local idof
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=obj, dofobj=dofobj, VALUE=ans, tsize=tsize, &
                 ivar=2, idof=1)
  CALL OK(tsize .EQ. 3, "GetValue_: ivar, idof, tsize")
  CALL OK(ALL(ABS(ans(1:3) - [21.0_DFP, 22.0_DFP, 23.0_DFP]) .LT. tol), &
          "GetValue_: ivar, idof, DOF_FMT")
  CALL GetValue_(obj=objnodes, dofobj=dofnodes, VALUE=ans, tsize=tsize, &
                 ivar=2, idof=1)
  CALL OK(ALL(ABS(ans(1:3) - [21.0_DFP, 22.0_DFP, 23.0_DFP]) .LT. tol), &
          "GetValue_: ivar, idof, NODES_FMT")
END BLOCK

! Test 3: physical variable with space and time components
BLOCK
  ans = 0.0_DFP
  CALL GetValue_(obj=obj, dofobj=dofobj, VALUE=ans, tsize=tsize, &
                 ivar=2, spaceCompo=2, timeCompo=1)
  CALL OK(tsize .EQ. 3, "GetValue_: spaceCompo, timeCompo, tsize")
  CALL OK(ALL(ABS(ans(1:3) - [31.0_DFP, 32.0_DFP, 33.0_DFP]) .LT. tol), &
          "GetValue_: spaceCompo, timeCompo, DOF_FMT")
  CALL GetValue_(obj=objnodes, dofobj=dofnodes, VALUE=ans, tsize=tsize, &
                 ivar=1, spaceCompo=1, timeCompo=1)
  CALL OK(ALL(ABS(ans(1:3) - [11.0_DFP, 12.0_DFP, 13.0_DFP]) .LT. tol), &
          "GetValue_: scalar ivar, NODES_FMT")
END BLOCK

DEALLOCATE (obj%val, objnodes%val)

END PROGRAM main

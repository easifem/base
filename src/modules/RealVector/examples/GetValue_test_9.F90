!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing GetValue for all nodes of one degree of freedom
!
! The vector has a scalar P (ivar 1, idof 1) and a 2D vector U
! (ivar 2, global idof 2 and 3) on 3 nodes.
! Entry (global idof, node) holds 10*idof + node.
! VALUE is a REAL(DFP) allocatable array; GetValue allocates it.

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

! Test 1: global idof
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)
  CALL GetValue(obj=obj, dofobj=dofobj, VALUE=ans, idof=3)
  CALL OK(SIZE(ans) .EQ. 3, "GetValue: idof, DOF_FMT, size")
  CALL OK(ALL(ABS(ans - [31.0_DFP, 32.0_DFP, 33.0_DFP]) .LT. tol), &
          "GetValue: idof, DOF_FMT, values")
  CALL GetValue(obj=objnodes, dofobj=dofnodes, VALUE=ans, idof=3)
  CALL OK(ALL(ABS(ans - [31.0_DFP, 32.0_DFP, 33.0_DFP]) .LT. tol), &
          "GetValue: idof, NODES_FMT")
END BLOCK

! Test 2: physical variable and local idof
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)
  CALL GetValue(obj=obj, dofobj=dofobj, VALUE=ans, ivar=2, idof=1)
  CALL OK(ALL(ABS(ans - [21.0_DFP, 22.0_DFP, 23.0_DFP]) .LT. tol), &
          "GetValue: ivar, idof, DOF_FMT")
  CALL GetValue(obj=objnodes, dofobj=dofnodes, VALUE=ans, ivar=2, idof=1)
  CALL OK(ALL(ABS(ans - [21.0_DFP, 22.0_DFP, 23.0_DFP]) .LT. tol), &
          "GetValue: ivar, idof, NODES_FMT")
END BLOCK

! Test 3: physical variable with space and time components
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:)
  CALL GetValue(obj=obj, dofobj=dofobj, VALUE=ans, ivar=2, &
                spaceCompo=2, timeCompo=1)
  CALL OK(ALL(ABS(ans - [31.0_DFP, 32.0_DFP, 33.0_DFP]) .LT. tol), &
          "GetValue: spaceCompo, timeCompo, DOF_FMT")
  CALL GetValue(obj=objnodes, dofobj=dofnodes, VALUE=ans, ivar=1, &
                spaceCompo=1, timeCompo=1)
  CALL OK(ALL(ABS(ans - [11.0_DFP, 12.0_DFP, 13.0_DFP]) .LT. tol), &
          "GetValue: scalar ivar, NODES_FMT")
END BLOCK

DEALLOCATE (obj%val, objnodes%val)

END PROGRAM main

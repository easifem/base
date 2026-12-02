!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing GetValue for all nodes of one degree of freedom
!
! The vector has a scalar P (idof 1) and a 2D vector U (idof 2, 3)
! on 3 nodes. Entry (idof, node) holds 10*idof + node.
! GetValue(obj, dofobj, VALUE, ...) should copy the values of one
! degree of freedom into the first entries of VALUE%val.
! VALUE%val must be allocated before the call. Here it is larger than
! needed, so only its first entries are checked.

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
TYPE(RealVector_) :: obj, objnodes, ans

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

ALLOCATE (ans%val(30))

! Test 1: global idof, DOF_FMT
BLOCK
  ans%val = 0.0_DFP
  CALL GetValue(obj=obj, dofobj=dofobj, VALUE=ans, idof=2)
  CALL OK(ALL(ABS(ans%val(1:3) - [21.0_DFP, 22.0_DFP, 23.0_DFP]) &
              .LT. tol), "GetValue: idof=2, DOF_FMT")
END BLOCK

! Test 2: global idof, NODES_FMT
BLOCK
  ans%val = 0.0_DFP
  CALL GetValue(obj=objnodes, dofobj=dofnodes, VALUE=ans, idof=3)
  CALL OK(ALL(ABS(ans%val(1:3) - [31.0_DFP, 32.0_DFP, 33.0_DFP]) &
              .LT. tol), "GetValue: idof=3, NODES_FMT")
END BLOCK

! Test 3: physical variable and its local idof
BLOCK
  ans%val = 0.0_DFP
  CALL GetValue(obj=obj, dofobj=dofobj, VALUE=ans, ivar=2, idof=2)
  CALL OK(ALL(ABS(ans%val(1:3) - [31.0_DFP, 32.0_DFP, 33.0_DFP]) &
              .LT. tol), "GetValue: ivar=2, idof=2")
END BLOCK

! Test 4: physical variable with space and time components
BLOCK
  ans%val = 0.0_DFP
  CALL GetValue(obj=obj, dofobj=dofobj, VALUE=ans, ivar=2, &
                spaceCompo=1, timeCompo=1)
  CALL OK(ALL(ABS(ans%val(1:3) - [21.0_DFP, 22.0_DFP, 23.0_DFP]) &
              .LT. tol), "GetValue: ivar=2, spaceCompo=1, timeCompo=1")
END BLOCK

DEALLOCATE (obj%val, objnodes%val, ans%val)

END PROGRAM main

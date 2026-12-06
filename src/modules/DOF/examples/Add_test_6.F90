!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing Add for one node with more than 1024 degrees of
! freedom (obj_Add8, obj_Add12, obj_Add13)
!
! The number of locations of the node is larger than the 1024-entry
! scratch buffer.

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: Add
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: NODES_FMT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B) :: ii

! Test 1 and 2: one variable "V" on 2 nodes with 1100 space components
! and 1 time component, so tdof = 1100.
! NODES_FMT: location of (node, idof) is (node - 1) * 1100 + idof
BLOCK
  TYPE(DOF_) :: obj
  REAL(DFP) :: vec(2200)

  CALL Initiate(obj=obj, tNodes=[2], names=["V"], spacecompo=[1100], &
                timecompo=[1], storagefmt=NODES_FMT)

  ! Test 1: obj_Add8, all 1100 dofs of node 2
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=obj, nodenum=2, VALUE=1.0_DFP, scale=1.0_DFP)
  CALL OK(ALL(ABS(vec(1:1100)) .LT. tol) .AND. &
          ALL(ABS(vec(1101:2200) - 1.0_DFP) .LT. tol), &
          "Add8: one node, 1100 dofs")

  ! Test 2: obj_Add13, 1100 space components of node 2
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=obj, nodenum=2, VALUE=2.0_DFP, scale=1.0_DFP, &
           ivar=1, spacecompo=[(ii, ii=1, 1100)], timecompo=1)
  CALL OK(ALL(ABS(vec(1:1100)) .LT. tol) .AND. &
          ALL(ABS(vec(1101:2200) - 2.0_DFP) .LT. tol), &
          "Add13: one node, 1100 space components")

  CALL DEALLOCATE(obj)
END BLOCK

! Test 3: one variable "U" on 2 nodes with 1 space component and 1100
! time components, so idof = timecompo and tdof = 1100.
BLOCK
  TYPE(DOF_) :: obj
  REAL(DFP) :: vec(2200)

  CALL Initiate(obj=obj, tNodes=[2], names=["U"], spacecompo=[1], &
                timecompo=[1100], storagefmt=NODES_FMT)

  ! obj_Add12, 1100 time components of node 1
  vec = 0.0_DFP
  CALL Add(vec=vec, obj=obj, nodenum=1, VALUE=3.0_DFP, scale=1.0_DFP, &
           ivar=1, spacecompo=1, timecompo=[(ii, ii=1, 1100)])
  CALL OK(ALL(ABS(vec(1:1100) - 3.0_DFP) .LT. tol) .AND. &
          ALL(ABS(vec(1101:2200)) .LT. tol), &
          "Add12: one node, 1100 time components")

  CALL DEALLOCATE(obj)
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: GetValue and GetValue_ with an empty idof return no values
!
! Description:
!   One vector variable V with 2 space components and 3 nodes.
!   With an empty `idof`, GetValue (obj_GetValue2) returns `v` of shape
!   (0, 0), and GetValue_ (obj_GetValue_2) returns `nrow = ncol = 0`.
!   Before the fix, both routines read `idof(1)`, which is out of
!   bounds.

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: GetValue
USE DOF_Method, ONLY: GetValue_
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj
REAL(DFP) :: val(6)
INTEGER(I4B) :: noval(0)

val = 1.0_DFP
CALL Initiate(obj=obj, tNodes=[3_I4B], names=["V"], &
              spacecompo=[2_I4B], timecompo=[1_I4B], storagefmt=DOF_FMT)

! Test 1: GetValue with an empty idof
BLOCK
  REAL(DFP), ALLOCATABLE :: v(:, :)
  CALL GetValue(v=v, val=val, obj=obj, idof=noval)
  CALL OK(ALL(SHAPE(v) .EQ. [0, 0]), "GetValue: empty idof gives (0, 0)")
END BLOCK

! Test 2: GetValue_ with an empty idof
BLOCK
  REAL(DFP) :: v(3, 3)
  INTEGER(I4B) :: nrow, ncol
  CALL GetValue_(v=v, val=val, nrow=nrow, ncol=ncol, obj=obj, idof=noval)
  CALL OK(nrow .EQ. 0, "GetValue_: empty idof gives nrow = 0")
  CALL OK(ncol .EQ. 0, "GetValue_: empty idof gives ncol = 0")
END BLOCK

CALL DEALLOCATE (obj)
END PROGRAM main

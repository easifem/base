!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: GetValue_(v, tsize, val, obj, idof, storageFMT) from DOF_FMT
!   to DOF_FMT (obj_GetValue_3)
!
! Description:
!   V has 2 space components on 4 nodes (dofs 1 and 2). P is a scalar on
!   2 nodes (dof 3). In DOF_FMT, dof 1 is at 1:4, dof 2 at 5:8 and dof 3
!   at 9:10. Each entry of val equals its position.
!   The dofs have different node counts and are not consecutive, so each
!   slice of val must use the range of its own dof.

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: GetValue_
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj
REAL(DFP) :: val(10), v(12)
INTEGER(I4B) :: ii, tsize

val = [(REAL(ii, DFP), ii=1, 10)]
CALL Initiate(obj=obj, tNodes=[4_I4B, 2_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[1_I4B, 1_I4B], &
              storagefmt=DOF_FMT)

! Test 1: idof = [3, 1], dofs in reverse order with different node counts
CALL GetValue_(v=v, tsize=tsize, val=val, obj=obj, &
               idof=[3_I4B, 1_I4B], storageFMT=DOF_FMT)
CALL OK(tsize .EQ. 6 .AND. &
        ALL(v(1:tsize) .EQ. [9, 10, 1, 2, 3, 4]), "idof [3, 1]")

! Test 2: idof = [1, 3], dofs that are not consecutive
CALL GetValue_(v=v, tsize=tsize, val=val, obj=obj, &
               idof=[1_I4B, 3_I4B], storageFMT=DOF_FMT)
CALL OK(tsize .EQ. 6 .AND. &
        ALL(v(1:tsize) .EQ. [1, 2, 3, 4, 9, 10]), "idof [1, 3]")

! Test 3: one dof only
CALL GetValue_(v=v, tsize=tsize, val=val, obj=obj, &
               idof=[2_I4B], storageFMT=DOF_FMT)
CALL OK(tsize .EQ. 4 .AND. ALL(v(1:tsize) .EQ. [5, 6, 7, 8]), &
        "idof [2]")

CALL DEALLOCATE (obj)
END PROGRAM main
